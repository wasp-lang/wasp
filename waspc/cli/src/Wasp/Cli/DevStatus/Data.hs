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
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), initialGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus (..), initialServerStatus)

-- | State of the running `wasp dev` session, written to `dev-status.json` for
-- other Wasp commands (`wasp db`, `wasp show status`) to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: ServerStatus,
    -- | 'Nothing' until the initial database migration check finishes.
    database :: Maybe DbMigrationStatus,
    -- | 'Nothing' until the first successful recompile.
    lastSuccessfulCompileStartedAt :: Maybe UTCTime
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      urls = Nothing,
      generatedApp = initialGeneratedAppStatus,
      server = initialServerStatus,
      database = Nothing,
      lastSuccessfulCompileStartedAt = Nothing
    }

isServerUpToDate :: DevStatus -> Bool
isServerUpToDate devStatus = case devStatus.server of
  ServerRunning serverCompileStartTime ->
    devStatus.generatedApp == UpToDate
      && maybe True (serverCompileStartTime >=) devStatus.lastSuccessfulCompileStartedAt
  _ -> False

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordGeneratedAppStatus :: GeneratedAppStatus -> DevStatus -> DevStatus
recordGeneratedAppStatus generatedAppStatus devStatus = devStatus {generatedApp = generatedAppStatus}

recordCompileSucceeded :: UTCTime -> DbMigrationStatus -> DevStatus -> DevStatus
recordCompileSucceeded compileStartTime dbMigrationStatus devStatus =
  devStatus
    { generatedApp = UpToDate,
      lastSuccessfulCompileStartedAt = Just compileStartTime,
      database = Just dbMigrationStatus
    }

recordServerStatus :: ServerStatus -> DevStatus -> DevStatus
recordServerStatus serverStatus devStatus = devStatus {server = serverStatus}

recordDbMigrationStatus :: DbMigrationStatus -> DevStatus -> DevStatus
recordDbMigrationStatus dbMigrationStatus devStatus = devStatus {database = Just dbMigrationStatus}
