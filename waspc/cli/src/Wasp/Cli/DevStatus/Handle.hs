module Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    withDevStatusHandle,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
    readDevStatus,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Monad (when)
import Control.Monad.Catch (MonadMask, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import StrongPath (Abs, Dir, Path', (</>))
import Wasp.Cli.DevStatus.Data (DevStatus)
import Wasp.Cli.DevStatus.File
  ( devStatusLockFileInWaspProjectDir,
    readDevStatusFile,
    removeDevStatusFile,
    writeDevStatusFile,
  )
import Wasp.Cli.DevStatus.Session (DevSession, makeInitialDevSession, toDevStatus)
import qualified Wasp.Cli.DevStatus.Session as Session
import Wasp.Cli.DevStatus.Urls (DevUrls)
import qualified Wasp.Cli.FileLock as FileLock
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Wasp.Cli.WatcherEvent (WatcherEvent)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus)
import Wasp.Project.Common (WaspProjectDir)

data DevStatusHandle = DevStatusHandle
  { waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    devSessionMVar :: MVar DevSession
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
      devSessionMVar <- liftIO $ newMVar initialDevSession
      action $ DevStatusHandle waspProjectDir devSessionMVar
  where
    initialDevSession = makeInitialDevSession pid
    lockFilePath = waspProjectDir </> devStatusLockFileInWaspProjectDir

    -- Outer bracket writes fresh status before taking the lock and deletes it
    -- after releasing the lock, so readers never see a held lock with stale data.
    withStatusFile =
      bracket_
        (liftIO $ writeDevStatusFile waspProjectDir $ toDevStatus initialDevSession)
        (liftIO $ removeDevStatusFile waspProjectDir)

recordDevUrls :: DevStatusHandle -> DevUrls -> IO ()
recordDevUrls devStatusHandle = updateDevSession devStatusHandle . Session.recordDevUrls

recordWatcherEvent :: DevStatusHandle -> WatcherEvent -> IO ()
recordWatcherEvent devStatusHandle = updateDevSession devStatusHandle . Session.recordWatcherEvent

recordServerStatus :: DevStatusHandle -> ServerStatus -> IO ()
recordServerStatus devStatusHandle = updateDevSession devStatusHandle . Session.recordServerStatus

updateDevSession :: DevStatusHandle -> (DevSession -> DevSession) -> IO ()
updateDevSession devStatusHandle updateSession =
  -- Holding the 'MVar' while writing the file keeps concurrent updates from
  -- overwriting each other's changes, in the value and in the file.
  modifyMVar_ devStatusHandle.devSessionMVar $ \devSession -> do
    let updatedDevSession = updateSession devSession
        updatedDevStatus = toDevStatus updatedDevSession
    -- Updates come for every file change, and most of them change nothing.
    when (updatedDevStatus /= toDevStatus devSession) $
      writeDevStatusFile devStatusHandle.waspProjectDir updatedDevStatus
    return updatedDevSession

-- | Reads the dev status if a `wasp dev` session is currently running.
readDevStatus :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatus waspProjectDir = do
  isRunning <- FileLock.isFileLockHeld $ waspProjectDir </> devStatusLockFileInWaspProjectDir
  if isRunning
    then readDevStatusFile waspProjectDir
    else return Nothing
