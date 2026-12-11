module Wasp.Cli.DevStatus
  ( DevStatus (..),
    DevStatusHandle,
    GeneratedAppStatus (..),
    CompileVersion (..),
    DevUrls,
    isServerUpToDate,
    withHandle,
    readDevStatus,
    makeDevUrls,
    recordDevUrls,
    recordGeneratedAppStatus,
    recordCompileSucceeded,
    recordServerStatus,
    recordDbMigrationStatus,
  )
where

import Control.Monad.IO.Class (liftIO)
import System.Process (getCurrentPid)
import Wasp.Cli.Command (Command, require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.DevStatus.Data (DevStatus (..), isServerUpToDate)
import Wasp.Cli.DevStatus.GeneratedAppStatus (CompileVersion (..), GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Handle
  ( DevStatusHandle,
    recordCompileSucceeded,
    recordDbMigrationStatus,
    recordDevUrls,
    recordGeneratedAppStatus,
    recordServerStatus,
    withDevStatusHandle,
  )
import qualified Wasp.Cli.DevStatus.Handle as Handle
import Wasp.Cli.DevStatus.Urls (DevUrls, makeDevUrls)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)

withHandle :: ProjectLock -> (DevStatusHandle -> Command a) -> Command a
withHandle projectLock action = do
  InWaspProject waspProjectDir <- require
  processId <- liftIO getCurrentPid
  withDevStatusHandle projectLock waspProjectDir (fromIntegral processId) action

readDevStatus :: Command (Maybe DevStatus)
readDevStatus = do
  InWaspProject waspProjectDir <- require
  liftIO $ Handle.readDevStatus waspProjectDir
