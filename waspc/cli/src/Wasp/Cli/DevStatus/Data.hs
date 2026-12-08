{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    makeInitialDevStatus,
    recordDevUrls,
    recordWatcherEvent,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), startingGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

-- | State of the running `wasp dev` session, written to `dev-status.json` for
-- other Wasp commands (`wasp show status`) to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      urls = Nothing,
      generatedApp = startingGeneratedAppStatus
    }

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordWatcherEvent :: WatcherEvent -> DevStatus -> DevStatus
recordWatcherEvent watcherEvent devStatus = case watcherEvent of
  WatchStarted -> devStatus {generatedApp = UpToDate}
  FileChanged _ -> devStatus
  RecompileTriggered -> devStatus {generatedApp = Compiling}
  Compiled (SuccessfulCompile _ _) -> devStatus {generatedApp = UpToDate}
  Compiled FailedCompile -> devStatus {generatedApp = CompilationFailed}
