module Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    withDevStatusHandle,
    updateDevStatus,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (IOException, catch)
import Control.Monad (when)
import Control.Monad.Catch (MonadMask, bracket)
import Control.Monad.IO.Class (MonadIO, liftIO)
import StrongPath (Abs, Dir, Path')
import Wasp.Cli.DevStatus.Data (DevStatus)
import Wasp.Cli.DevStatus.File (removeDevStatusFile, writeDevStatusFile)
import Wasp.Project.Common (WaspProjectDir)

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

updateDevStatus :: DevStatusHandle -> (DevStatus -> DevStatus) -> IO ()
updateDevStatus devStatusHandle updateStatus =
  -- Holding the 'MVar' while writing the file keeps concurrent updates from
  -- overwriting each other's changes, in the value and in the file.
  modifyMVar_ devStatusHandle.devStatusMVar $ \devStatus -> do
    let updatedDevStatus = updateStatus devStatus
    -- Updates come for every file change, and most of them change nothing.
    when (updatedDevStatus /= devStatus) $
      -- A failed write must not stop `wasp start`, and the next change rewrites
      -- the whole file anyway.
      writeDevStatusFile devStatusHandle.waspProjectDir updatedDevStatus `catch` \(_ :: IOException) -> return ()
    return updatedDevStatus
