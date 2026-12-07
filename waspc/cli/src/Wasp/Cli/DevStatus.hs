module Wasp.Cli.DevStatus
  ( DevStatus (..),
    DevStatusHandle,
    DevStatusState,
    GeneratedAppStatus (..),
    DevUrls,
    withHandle,
    read,
    update,
    makeDevUrls,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
  )
where

import Control.Monad.IO.Class (liftIO)
import System.Process (getCurrentPid)
import Wasp.Cli.Command (Command, require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    DevStatusState,
    makeInitialDevStatusState,
    recordDevUrls,
    recordServerStatus,
    recordWatcherEvent,
  )
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    readDevStatus,
    updateDevStatus,
    withDevStatusHandle,
  )
import Wasp.Cli.DevStatus.Urls (DevUrls, makeDevUrls)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Prelude hiding (read)

withHandle :: ProjectLock -> (DevStatusHandle -> Command a) -> Command a
withHandle projectLock action = do
  InWaspProject waspProjectDir <- require
  processId <- liftIO getCurrentPid
  withDevStatusHandle projectLock waspProjectDir (makeInitialDevStatusState $ fromIntegral processId) action

read :: Command (Maybe DevStatus)
read = do
  InWaspProject waspProjectDir <- require
  liftIO $ readDevStatus waspProjectDir

update :: DevStatusHandle -> (DevStatusState -> DevStatusState) -> IO ()
update = updateDevStatus
