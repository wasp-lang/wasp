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
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), initialGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus (..), initialServerStatus)

-- | State of the running `wasp dev` session, written to `dev-status.json` for
-- other Wasp commands (`wasp db`, `wasp show status`) to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: ServerStatus,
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

recordCompileSucceeded :: UTCTime -> DevStatus -> DevStatus
recordCompileSucceeded compileStartTime devStatus =
  devStatus
    { generatedApp = UpToDate,
      lastSuccessfulCompileStartedAt = Just compileStartTime
    }

recordServerStatus :: ServerStatus -> DevStatus -> DevStatus
recordServerStatus serverStatus devStatus = devStatus {server = serverStatus}
