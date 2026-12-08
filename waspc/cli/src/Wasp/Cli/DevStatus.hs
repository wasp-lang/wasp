module Wasp.Cli.DevStatus
  ( DevStatus (..),
    DevStatusHandle,
    GeneratedAppStatus (..),
    DevUrls,
    isServerUpToDate,
    withHandle,
    read,
    makeDevUrls,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
    recordDbMigrationStatus,
  )
where

import Control.Monad.IO.Class (liftIO)
import System.Process (getCurrentPid)
import Wasp.Cli.Command (Command, require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.DevStatus.Data (DevStatus (..), isServerUpToDate)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    readDevStatus,
    recordDbMigrationStatus,
    recordDevUrls,
    recordServerStatus,
    recordWatcherEvent,
    withDevStatusHandle,
  )
import Wasp.Cli.DevStatus.Urls (DevUrls, makeDevUrls)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Prelude hiding (read)

withHandle :: ProjectLock -> (DevStatusHandle -> Command a) -> Command a
withHandle projectLock action = do
  InWaspProject waspProjectDir <- require
  processId <- liftIO getCurrentPid
  withDevStatusHandle projectLock waspProjectDir (fromIntegral processId) action

read :: Command (Maybe DevStatus)
read = do
  InWaspProject waspProjectDir <- require
  liftIO $ readDevStatus waspProjectDir
