{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    makeInitialDevStatus,
    isServerUpToDate,
    recordDevUrls,
    recordGeneratedAppStatus,
    recordCompileSucceeded,
    recordServerStatus,
    recordDbMigrationStatus,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Wasp.Cli.DevStatus.GeneratedAppStatus (CompileVersion (..), GeneratedAppStatus (..), initialGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (CompileStartTime, ServerStatus (..), initialServerStatus)

-- | State of a running `wasp dev` session, for other Wasp commands to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: ServerStatus,
    database :: Maybe DbMigrationStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      -- 'Nothing' until the initial compile finishes.
      urls = Nothing,
      generatedApp = initialGeneratedAppStatus,
      server = initialServerStatus,
      -- 'Nothing' until the initial database migration check finishes.
      database = Nothing
    }

isServerUpToDate :: DevStatus -> Bool
isServerUpToDate devStatus = case (devStatus.generatedApp, devStatus.server) of
  (UpToDate InitialCompile, ServerRunning _) -> True
  (UpToDate (RecompiledAt compileStartTime), ServerRunning serverCompileStartTime) ->
    serverCompileStartTime >= compileStartTime
  _ -> False

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordGeneratedAppStatus :: GeneratedAppStatus -> DevStatus -> DevStatus
recordGeneratedAppStatus generatedAppStatus devStatus = devStatus {generatedApp = generatedAppStatus}

recordCompileSucceeded :: CompileStartTime -> DbMigrationStatus -> DevStatus -> DevStatus
recordCompileSucceeded compileStartTime dbMigrationStatus devStatus =
  devStatus
    { generatedApp = UpToDate $ RecompiledAt compileStartTime,
      database = Just dbMigrationStatus
    }

recordServerStatus :: ServerStatus -> DevStatus -> DevStatus
recordServerStatus serverStatus devStatus = devStatus {server = serverStatus}

recordDbMigrationStatus :: DbMigrationStatus -> DevStatus -> DevStatus
recordDbMigrationStatus dbMigrationStatus devStatus = devStatus {database = Just dbMigrationStatus}
