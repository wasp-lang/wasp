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
import StrongPath (Abs, Dir, Path')
import Wasp.Cli.DevStatus.Data (DevStatus, makeInitialDevStatus)
import Wasp.Cli.DevStatus.Data qualified as Data
import Wasp.Cli.DevStatus.File
  ( readDevStatusFile,
    removeDevStatusFile,
    writeDevStatusFile,
  )
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Wasp.Cli.ProjectLock.Handle qualified as ProjectLock.Handle
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (CompileStartTime, ServerStatus)
import Wasp.Project.Common (WaspProjectDir)

data DevStatusHandle = DevStatusHandle
  { waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    devStatusMVar :: MVar DevStatus
  }

-- | Writes the initial dev status file and removes it once the action finishes.
--
-- Requires holding the 'ProjectLock' so no other Wasp command can write to the
-- status file concurrently.
withDevStatusHandle ::
  (MonadIO m, MonadMask m) =>
  ProjectLock ->
  Path' Abs (Dir WaspProjectDir) ->
  WaspProcessId ->
  (DevStatusHandle -> m a) ->
  m a
withDevStatusHandle projectLock waspProjectDir pid action =
  withStatusFile $
    ProjectLock.Handle.withDevLock projectLock $ do
      devStatusMVar <- liftIO $ newMVar initialDevStatus
      action $ DevStatusHandle waspProjectDir devStatusMVar
  where
    initialDevStatus = makeInitialDevStatus pid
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
  isWaspDevRunning <- ProjectLock.Handle.isDevLockHeld waspProjectDir
  if isWaspDevRunning
    then readDevStatusFile waspProjectDir
    else return Nothing
