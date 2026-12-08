module Wasp.Cli.ProjectLock.Handle
  ( ProjectLock,
    tryWithProjectLock,
    WaspProjectLockfile,
    projectLockFileInWaspProjectDir,
  )
where

import Control.Exception (IOException, try)
import Control.Monad.Catch (MonadMask)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as B
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import qualified StrongPath as SP
import System.Process (getCurrentPid)
import Wasp.Cli.FileLock (FileLock)
import qualified Wasp.Cli.FileLock as FileLock
import Wasp.Cli.ProjectLock.Data (ProjectLockData (..))
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)

-- | This file has some information about any process currently running in the
-- project, and is protected by a OS advisory lock to avoid multiple processes
-- working at the same time.
data WaspProjectLockfile

projectLockFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File WaspProjectLockfile)
projectLockFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|.projectlock|]

-- | The project lock, as held by the current process.
newtype ProjectLock = ProjectLock FileLock

-- | Tries to hold an exclusive OS-level advisory lock on the project's lock
-- file for the duration of the action.
--
-- On success, writes our info into the lock file, for other processes that find
-- the project locked to read, and passes the lock to the action.
tryWithProjectLock ::
  (MonadIO m, MonadMask m) =>
  Path' Abs (Dir WaspProjectDir) ->
  (Either (Maybe ProjectLockData) ProjectLock -> m a) ->
  m a
tryWithProjectLock waspProjectDir action =
  FileLock.tryWithFileLock lockFilePath $ \case
    Just fileLock -> do
      let projectLock = ProjectLock fileLock
      liftIO $ writeProjectLockData projectLock
      action $ Right projectLock
    Nothing -> do
      maybeLockData <- liftIO readProjectLockData
      action $ Left maybeLockData
  where
    lockFilePath = waspProjectDir </> projectLockFileInWaspProjectDir

    -- NOTE: We treat the data as unknown if we can't read or parse the file.
    -- That can happen if the owner is in the middle of rewriting it, or on
    -- Windows, where the lock stops other processes from reading the file.
    readProjectLockData :: IO (Maybe ProjectLockData)
    readProjectLockData =
      try (B.readFile $ SP.fromAbsFile lockFilePath) >>= \case
        Left (_ :: IOException) -> return Nothing
        Right contents -> return $ Aeson.decodeStrict contents

writeProjectLockData :: ProjectLock -> IO ()
writeProjectLockData (ProjectLock fileLock) = do
  processId <- getCurrentPid
  FileLock.overwriteLockedFile fileLock
    $ Aeson.encode
    $ ProjectLockData {pid = fromIntegral processId}
