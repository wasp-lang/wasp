{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus
  ( DevStatus (..),
    DevStatusHandle,
    GeneratedAppStatus (..),
    CompileVersion (..),
    DevUrls (..),
    isServerUpToDate,
    withDevStatusReporting,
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
import Wasp.Cli.DevStatus.Internal
  ( CompileVersion (..),
    DevStatus (..),
    DevStatusHandle,
    DevUrls (..),
    GeneratedAppStatus (..),
    isServerUpToDate,
    makeDevUrls,
    recordCompileSucceeded,
    recordDbMigrationStatus,
    recordDevUrls,
    recordGeneratedAppStatus,
    recordServerStatus,
  )
import Wasp.Cli.DevStatus.Internal qualified as Internal
import Wasp.Cli.ProjectLock.Handle (ProjectLock)

withDevStatusReporting :: ProjectLock -> (DevStatusHandle -> Command a) -> Command a
withDevStatusReporting projectLock action = do
  InWaspProject waspProjectDir <- require
  processId <- liftIO getCurrentPid
  Internal.withDevStatusReportingInDir projectLock waspProjectDir (fromIntegral processId) action

readDevStatus :: Command (Maybe DevStatus)
readDevStatus = do
  InWaspProject waspProjectDir <- require
  liftIO $ Internal.readDevStatusInDir waspProjectDir
