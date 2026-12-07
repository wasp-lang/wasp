module Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    withDevStatusHandle,
    updateDevStatus,
    readDevStatus,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Monad (when)
import Control.Monad.Catch (MonadMask, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import StrongPath (Abs, Dir, Path', (</>))
import Wasp.Cli.DevStatus.Data (DevStatus, DevStatusState, toDevStatus)
import Wasp.Cli.DevStatus.File
  ( devStatusLockFileInWaspProjectDir,
    readDevStatusFile,
    removeDevStatusFile,
    writeDevStatusFile,
  )
import qualified Wasp.Cli.FileLock as FileLock
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Wasp.Project.Common (WaspProjectDir)

data DevStatusHandle = DevStatusHandle
  { waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    devStatusStateMVar :: MVar DevStatusState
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
  DevStatusState ->
  (DevStatusHandle -> m a) ->
  m a
withDevStatusHandle _projectLock waspProjectDir initialDevStatusState action =
  withStatusFile $
    FileLock.withFileLock lockFilePath $ \_devStatusLock -> do
      devStatusStateMVar <- liftIO $ newMVar initialDevStatusState
      action $ DevStatusHandle waspProjectDir devStatusStateMVar
  where
    lockFilePath = waspProjectDir </> devStatusLockFileInWaspProjectDir

    -- Outer bracket writes fresh status before taking the lock and deletes it
    -- after releasing the lock, so readers never see a held lock with stale data.
    withStatusFile =
      bracket_
        (liftIO $ writeDevStatusFile waspProjectDir $ toDevStatus initialDevStatusState)
        (liftIO $ removeDevStatusFile waspProjectDir)

updateDevStatus :: DevStatusHandle -> (DevStatusState -> DevStatusState) -> IO ()
updateDevStatus devStatusHandle updateState =
  -- Holding the 'MVar' while writing the file keeps concurrent updates from
  -- overwriting each other's changes, in the value and in the file.
  modifyMVar_ devStatusHandle.devStatusStateMVar $ \devStatusState -> do
    let updatedDevStatusState = updateState devStatusState
        updatedDevStatus = toDevStatus updatedDevStatusState
    -- Updates come for every file change, and most of them change nothing.
    when (updatedDevStatus /= toDevStatus devStatusState) $
      writeDevStatusFile devStatusHandle.waspProjectDir updatedDevStatus
    return updatedDevStatusState

-- | Reads the dev status if a `wasp dev` session is currently running.
readDevStatus :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatus waspProjectDir = do
  isRunning <- FileLock.isFileLockHeld $ waspProjectDir </> devStatusLockFileInWaspProjectDir
  if isRunning
    then readDevStatusFile waspProjectDir
    else return Nothing
