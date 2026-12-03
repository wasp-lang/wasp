module Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    withDevStatusHandle,
    updateDevStatus,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (IOException, catch)
import Control.Monad.Catch (MonadMask, bracket)
import Control.Monad.IO.Class (MonadIO, liftIO)
import StrongPath (Abs, Dir, Path')
import Wasp.Cli.DevStatus.Data (DevStatus)
import Wasp.Cli.DevStatus.File (removeDevStatusFile, writeDevStatusFile)
import Wasp.Project.Common (WaspProjectDir)

-- | The 'DevStatus' of the current `wasp start` session, mirrored to the dev
-- status file.
data DevStatusHandle = DevStatusHandle
  { waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    devStatusMVar :: MVar DevStatus
  }

-- | Writes the initial dev status file, and removes it once the action
-- finishes.
withDevStatusHandle ::
  (MonadIO m, MonadMask m) =>
  Path' Abs (Dir WaspProjectDir) ->
  DevStatus ->
  (DevStatusHandle -> m a) ->
  m a
withDevStatusHandle waspProjectDir initialDevStatus =
  bracket (liftIO createHandle) (liftIO . removeDevStatusFile . (.waspProjectDir))
  where
    createHandle = do
      writeDevStatusFile waspProjectDir initialDevStatus
      DevStatusHandle waspProjectDir <$> newMVar initialDevStatus

-- | Holding the 'MVar' while writing the file keeps concurrent updates from
-- overwriting each other's changes, in the value and in the file.
--
-- The file is only a mirror for other processes, so failing to write it must
-- not stop `wasp start`. We ignore the error, since the next update rewrites
-- the whole file anyway.
updateDevStatus :: DevStatusHandle -> (DevStatus -> DevStatus) -> IO ()
updateDevStatus devStatusHandle updateStatus =
  modifyMVar_ devStatusHandle.devStatusMVar $ \devStatus -> do
    let updatedDevStatus = updateStatus devStatus
    writeDevStatusFile devStatusHandle.waspProjectDir updatedDevStatus `catch` \(_ :: IOException) -> return ()
    return updatedDevStatus
