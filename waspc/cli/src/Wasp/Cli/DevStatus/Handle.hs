module Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    withDevStatusHandle,
    recordDevUrls,
    recordGeneratedAppStatus,
    recordCompileSucceeded,
    recordServerStatus,
    recordDbMigrationStatus,
    readDevStatus,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Monad (when)
import Control.Monad.Catch (MonadMask, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import Wasp.Cli.DevStatus.Data (DevStatus, makeInitialDevStatus)
import qualified Wasp.Cli.DevStatus.Data as Data
import Wasp.Cli.DevStatus.File
  ( readDevStatusFile,
    removeDevStatusFile,
    writeDevStatusFile,
  )
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import qualified Wasp.Cli.FileLock as FileLock
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
<<<<<<< HEAD
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus)
=======
import Wasp.Generator.ServerGenerator.ServerStatus (CompileStartTime, ServerStatus)
>>>>>>> miho/dev-status/05-db-migration-status-type
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)

-- | Empty lock file held exclusively while `wasp dev` runs, so readers can
-- tell a live dev status file from one left behind by a crash.
data DevStatusLockFile

devStatusLockFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File DevStatusLockFile)
devStatusLockFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|.dev-status.lock|]

data DevStatusHandle = DevStatusHandle
  { waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    devStatusMVar :: MVar DevStatus
  }

-- | Writes the initial dev status file, locks the dev status lock for the
-- duration of the action, and removes the status file once the action finishes.
--
-- Requires holding the 'ProjectLock' so no other Wasp command can write to the
-- status file before the dev status lock is acquired.
withDevStatusHandle ::
  (MonadIO m, MonadMask m) =>
  ProjectLock ->
  Path' Abs (Dir WaspProjectDir) ->
  WaspProcessId ->
  (DevStatusHandle -> m a) ->
  m a
withDevStatusHandle _projectLock waspProjectDir pid action =
  withStatusFile $
    FileLock.withFileLock lockFilePath $ \_devStatusLock -> do
      devStatusMVar <- liftIO $ newMVar initialDevStatus
      action $ DevStatusHandle waspProjectDir devStatusMVar
  where
    initialDevStatus = makeInitialDevStatus pid
    lockFilePath = waspProjectDir </> devStatusLockFileInWaspProjectDir

    -- Outer bracket writes fresh status before taking the lock and deletes it
    -- after releasing the lock, so readers never see a held lock with stale data.
    withStatusFile =
      bracket_
        (liftIO $ writeDevStatusFile waspProjectDir initialDevStatus)
        (liftIO $ removeDevStatusFile waspProjectDir)

recordDevUrls :: DevStatusHandle -> DevUrls -> IO ()
recordDevUrls devStatusHandle = updateDevStatus devStatusHandle . Data.recordDevUrls

recordGeneratedAppStatus :: DevStatusHandle -> GeneratedAppStatus -> IO ()
recordGeneratedAppStatus devStatusHandle = updateDevStatus devStatusHandle . Data.recordGeneratedAppStatus

recordCompileSucceeded :: DevStatusHandle -> CompileStartTime -> DbMigrationStatus -> IO ()
recordCompileSucceeded devStatusHandle compileStartTime =
  updateDevStatus devStatusHandle . Data.recordCompileSucceeded compileStartTime

recordServerStatus :: DevStatusHandle -> ServerStatus -> IO ()
recordServerStatus devStatusHandle = updateDevStatus devStatusHandle . Data.recordServerStatus

recordDbMigrationStatus :: DevStatusHandle -> DbMigrationStatus -> IO ()
recordDbMigrationStatus devStatusHandle = updateDevStatus devStatusHandle . Data.recordDbMigrationStatus

updateDevStatus :: DevStatusHandle -> (DevStatus -> DevStatus) -> IO ()
updateDevStatus devStatusHandle updateStatus =
  -- Holding the 'MVar' while writing the file keeps concurrent updates from
  -- overwriting each other's changes, in the value and in the file.
  modifyMVar_ devStatusHandle.devStatusMVar $ \devStatus -> do
    let updatedDevStatus = updateStatus devStatus
    when (updatedDevStatus /= devStatus) $
      writeDevStatusFile devStatusHandle.waspProjectDir updatedDevStatus
    return updatedDevStatus

readDevStatus :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatus waspProjectDir = do
  isWaspDevRunning <- FileLock.isFileLockHeld $ waspProjectDir </> devStatusLockFileInWaspProjectDir
  if isWaspDevRunning
    then readDevStatusFile waspProjectDir
    else return Nothing
