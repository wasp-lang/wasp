module Wasp.Cli.ProjectLock.Handle
  ( ProjectLock,
    tryWithProjectLock,
    withDevLock,
    isDevLockHeld,
    WaspProjectLockfile,
    projectLockFileInWaspProjectDir,
  )
where

import Control.Exception (IOException, bracketOnError, finally, try)
import Control.Monad.Catch (MonadMask, bracket, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Lukko qualified
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import StrongPath qualified as SP
import System.Directory qualified as Directory
import System.File.OsPath.Internal (openFileWithCloseOnExec)
import System.IO (Handle, IOMode (ReadMode, ReadWriteMode), SeekMode (AbsoluteSeek), hClose, hFlush, hSeek, hSetFileSize, withFile)
import System.OsPath qualified as OsPath
import System.Process (getCurrentPid)
import Wasp.Cli.ProjectLock.Data (ProjectLockData (..))
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)
import Wasp.Util.IO.Retry (constPause, retry)

-- | This file has some information about any process currently running in the
-- project, and is protected by a OS advisory lock to avoid multiple processes
-- working at the same time.
data WaspProjectLockfile

projectLockFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File WaspProjectLockfile)
projectLockFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|.projectlock|]

-- | The project lock, as held by the current process.
newtype ProjectLock = ProjectLock Handle

-- | Tries to hold an exclusive OS-level advisory lock on the project's lock
-- file for the duration of the action, creating the file if needed.
--
-- This lock is a kernel-level mechanism, called "advisory" because it is not
-- enforced, it's up to cooperating processes to check for the lock and respect
-- it. The lock is linked to the lifetime of the open file 'Handle', and it is
-- automatically released by the kernel when the process exits (even if it
-- crashes).
--
-- On success, writes our info into the lock file, for other processes that find
-- the project locked to read, and passes the lock to the action.
--
-- NOTE: By common convention, the lock file is intentionally **never deleted**,
-- even when the lock is released. This avoids subtle race conditions enabled by
-- POSIX's file handle semantics. See
-- https://theworld.com/~swmcd/steven/tech/flock.html#:~:text=DON%27T%20unlink
-- for an example.
tryWithProjectLock ::
  (MonadIO m, MonadMask m) =>
  Path' Abs (Dir WaspProjectDir) ->
  (Either (Maybe ProjectLockData) ProjectLock -> m a) ->
  m a
tryWithProjectLock waspProjectDir =
  bracket (liftIO tryAcquire) (liftIO . mapM_ releaseProjectLock)
  where
    lockFilePath = waspProjectDir </> projectLockFileInWaspProjectDir
    tenMilliseconds = 10000
    maxLockRetries = 5

    tryAcquire :: IO (Either (Maybe ProjectLockData) ProjectLock)
    tryAcquire = do
      Directory.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent lockFilePath
      -- Why we retry:
      -- 1. `isDevLockHeld` (used by `wasp show status`) checks whether `wasp dev`
      --    is running by briefly taking and releasing a shared lock on this file.
      -- 2. If a command tries to acquire an exclusive lock during that instant,
      --    it fails even though no command is really holding the project.
      -- 3. Retrying for up to 50ms avoids failing on that brief shared lock,
      --    while adding at most 50ms when another command genuinely holds the lock.
      --
      -- We considered using a separate lock file for `wasp dev`, but decided
      -- against it to avoid the complexity of keeping two locks in sync.
      retry (constPause tenMilliseconds) maxLockRetries tryAcquireOnce >>= \case
        Right projectLock -> return $ Right projectLock
        Left () -> Left <$> readProjectLockData lockFilePath

    tryAcquireOnce :: IO (Either () ProjectLock)
    tryAcquireOnce = do
      -- Open with close-on-exec so child processes (e.g. `npm install`) don't
      -- inherit the descriptor and keep holding the lock if we are killed with SIGKILL.
      lockFileOsPath <- OsPath.encodeFS $ SP.fromAbsFile lockFilePath
      bracketOnError (openFileWithCloseOnExec lockFileOsPath ReadWriteMode) hClose $ \lockFileHandle ->
        Lukko.hTryLock lockFileHandle Lukko.ExclusiveLock >>= \case
          True -> do
            let projectLock = ProjectLock lockFileHandle
            writeProjectLockData projectLock False
            return $ Right projectLock
          False -> do
            hClose lockFileHandle
            return $ Left ()

-- | Marks the held project lock as a live `wasp dev` session for the duration
-- of the action, and clears it on exit.
withDevLock :: (MonadIO m, MonadMask m) => ProjectLock -> m a -> m a
withDevLock projectLock =
  bracket_
    (liftIO $ writeProjectLockData projectLock True)
    (liftIO $ writeProjectLockData projectLock False)

-- | Reports whether a `wasp dev` session currently holds the project lock.
isDevLockHeld :: Path' Abs (Dir WaspProjectDir) -> IO Bool
isDevLockHeld waspProjectDir = do
  isHeld <- isProjectLockHeld lockFilePath
  if isHeld
    then maybe False (.isDevSession) <$> readProjectLockData lockFilePath
    else return False
  where
    lockFilePath = waspProjectDir </> projectLockFileInWaspProjectDir

isProjectLockHeld :: Path' Abs (File WaspProjectLockfile) -> IO Bool
isProjectLockHeld lockFilePath =
  try (withFile (SP.fromAbsFile lockFilePath) ReadMode isLockHeldByOthers) >>= \case
    Left (_ :: IOException) -> return False
    Right isHeld -> return isHeld
  where
    -- The OS can't tell us if the lock is held. We probe with a shared lock so
    -- we can open the file in ReadMode and concurrent readers don't interfere
    -- with each other.
    isLockHeldByOthers lockFileHandle =
      Lukko.hTryLock lockFileHandle Lukko.SharedLock >>= \case
        True -> Lukko.hUnlock lockFileHandle >> return False
        False -> return True

-- NOTE: We treat the data as unknown if we can't read or parse the file.
-- That can happen if the owner is in the middle of rewriting it, or on
-- Windows, where the lock stops other processes from reading the file.
readProjectLockData :: Path' Abs (File WaspProjectLockfile) -> IO (Maybe ProjectLockData)
readProjectLockData lockFilePath =
  try (B.readFile $ SP.fromAbsFile lockFilePath) >>= \case
    Left (_ :: IOException) -> return Nothing
    Right contents -> return $ Aeson.decodeStrict contents

writeProjectLockData :: ProjectLock -> Bool -> IO ()
writeProjectLockData (ProjectLock lockFileHandle) isDevSession = do
  processId <- getCurrentPid
  hSetFileSize lockFileHandle 0
  hSeek lockFileHandle AbsoluteSeek 0
  BL.hPut lockFileHandle
    $ Aeson.encode
    $ ProjectLockData {pid = fromIntegral processId, isDevSession}
  hFlush lockFileHandle

releaseProjectLock :: ProjectLock -> IO ()
releaseProjectLock (ProjectLock lockFileHandle) =
  Lukko.hUnlock lockFileHandle `finally` hClose lockFileHandle
