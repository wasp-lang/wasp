-- | OS-level advisory file locks.
--
-- Advisory locks are a kernel-level mechanism: they are not enforced, it's up
-- to cooperating processes to check for the lock and respect it. A lock is
-- linked to the lifetime of the open file 'Handle' and is automatically
-- released by the kernel when the process exits (even if it crashes).
--
-- NOTE: By common convention, lock files are intentionally **never deleted**,
-- even when the lock is released. This avoids subtle race conditions enabled by
-- POSIX's file handle semantics. See
-- https://theworld.com/~swmcd/steven/tech/flock.html#:~:text=DON%27T%20unlink
-- for an example.
module Wasp.Cli.FileLock
  ( FileLock,
    withFileLock,
    isFileLockHeld,
  )
where

import Control.Exception (IOException, try)
import Control.Monad.Catch (MonadMask, bracket, bracketOnError, finally)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Lukko
import StrongPath (Abs, File, Path')
import qualified StrongPath as SP
import qualified System.Directory as Directory
import System.IO (Handle, IOMode (ReadMode, ReadWriteMode), hClose, openFile, withFile)

-- | An exclusive OS-level advisory lock held by the current process.
newtype FileLock = FileLock Handle

-- | Holds an exclusive lock on the given file for the duration of the action,
-- creating the file and parent directories if needed. Waits if another process
-- holds the lock.
withFileLock ::
  (MonadIO m, MonadMask m) =>
  Path' Abs (File f) ->
  (FileLock -> m a) ->
  m a
withFileLock lockFilePath =
  bracket (liftIO acquireLock) (liftIO . releaseLock)
  where
    acquireLock = do
      Directory.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent lockFilePath
      bracketOnError (openFile (SP.fromAbsFile lockFilePath) ReadWriteMode) hClose $ \lockFileHandle -> do
        Lukko.hLock lockFileHandle Lukko.ExclusiveLock
        return $ FileLock lockFileHandle

    releaseLock (FileLock lockFileHandle) =
      Lukko.hUnlock lockFileHandle `finally` hClose lockFileHandle

-- | Reports whether another process currently holds an exclusive lock on the
-- file. Never creates the file.
isFileLockHeld :: Path' Abs (File f) -> IO Bool
isFileLockHeld lockFilePath =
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
