{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    makeInitialDevStatus,
    isServerUpToDate,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), startingGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus (..), initialServerStatus)
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))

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
      generatedApp = startingGeneratedAppStatus,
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

recordWatcherEvent :: WatcherEvent -> DevStatus -> DevStatus
recordWatcherEvent watcherEvent devStatus = case watcherEvent of
  WatchStarted -> devStatus {generatedApp = UpToDate}
  FileChanged _ -> devStatus
  RecompileTriggered -> devStatus {generatedApp = Compiling}
  Compiled (SuccessfulCompile _ compileChanges) ->
    devStatus
      { generatedApp = UpToDate,
        lastSuccessfulCompileStartedAt = Just $ _compileStartTime compileChanges
      }
  Compiled FailedCompile -> devStatus {generatedApp = CompilationFailed}

recordServerStatus :: ServerStatus -> DevStatus -> DevStatus
recordServerStatus serverStatus devStatus = devStatus {server = serverStatus}
