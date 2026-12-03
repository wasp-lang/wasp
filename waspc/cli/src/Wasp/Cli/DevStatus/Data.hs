{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    DevUrls (..),
    makeDevUrls,
    makeInitialDevStatus,
    recordDevUrls,
    recordWatcherStatus,
    recordCompileOutcome,
    recordServerStatus,
    isServerUpToDate,
  )
where

import Data.Aeson (FromJSON, ToJSON (..), defaultOptions, genericToJSON)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Network.URI (URI)
import System.Exit (ExitCode (..))
import Wasp.Cli.ProjectLock.Data (WaspProcessId, WatcherStatus (..), startingWatcherStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util (jsonSet)
import Wasp.Util.Network.URI (showUri)

-- | Describes the running `wasp start` session.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: WatcherStatus,
    server :: ServerStatus,
    -- | 'Nothing' until the first recompile.
    lastCompileStartedAt :: Maybe UTCTime
  }
  deriving (Show, Eq, Generic, FromJSON)

-- | Also writes whether the server is up to date, which decoding ignores since
-- it's derived from the other fields.
instance ToJSON DevStatus where
  toJSON devStatus =
    jsonSet "server" serverJson $ genericToJSON defaultOptions devStatus
    where
      serverJson = jsonSet "upToDate" (toJSON $ isServerUpToDate devStatus) (toJSON devStatus.server)

instance Inspectable DevStatus where
  inspect devStatus =
    [ InspectionEntry "wasp start" [("PID", show devStatus.pid)],
      InspectionEntry "Generated app" [("Status", showWatcherStatus devStatus.generatedApp)],
      InspectionEntry "Server" $
        [ ("Status", showServerStatus devStatus.server),
          ("Up to date", showYesNo $ isServerUpToDate devStatus)
        ]
          ++ serverDownReasonRows devStatus.server
    ]
      ++ maybe [] inspect devStatus.urls
    where
      showWatcherStatus Compiling = "Compiling"
      showWatcherStatus UpToDate = "Up to date"
      showWatcherStatus CompilationFailed = "Compilation failed"

      showServerStatus (ServerRunning _) = "Running"
      showServerStatus (ServerUpdating _) = "Updating"
      showServerStatus (ServerDown _) = "Down"

      serverDownReasonRows (ServerDown downReason) = [("Reason", showServerDownReason downReason)]
      serverDownReasonRows _ = []

      showServerDownReason CompileFailed = "Compilation failed"
      showServerDownReason BundleFailed = "Bundling failed"
      showServerDownReason (ProcessExited ExitSuccess) = "Process exited"
      showServerDownReason (ProcessExited (ExitFailure code)) = "Process exited with code " ++ show code

      showYesNo True = "Yes"
      showYesNo False = "No"

data DevUrls = DevUrls
  { client :: URI,
    server :: URI
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

instance Inspectable DevUrls where
  inspect devUrls =
    [ InspectionEntry
        "URLs"
        [ ("Client", showUri devUrls.client),
          ("Server", showUri devUrls.server)
        ]
    ]

makeDevUrls :: ProjectRunConfig -> DevUrls
makeDevUrls projectRunConfig =
  DevUrls
    { client = projectRunConfig.clientUrl,
      server = projectRunConfig.serverUrl
    }

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      urls = Nothing,
      generatedApp = startingWatcherStatus,
      server = ServerUpdating Nothing,
      lastCompileStartedAt = Nothing
    }

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordWatcherStatus :: WatcherStatus -> DevStatus -> DevStatus
recordWatcherStatus watcherStatus devStatus = devStatus {generatedApp = watcherStatus}

recordCompileOutcome :: CompileOutcome -> DevStatus -> DevStatus
recordCompileOutcome compileOutcome devStatus = devStatus {lastCompileStartedAt = Just compileStartTime}
  where
    compileStartTime = case compileOutcome of
      SuccessfulCompile _ compileChanges -> _compileStartTime compileChanges
      FailedCompile failedCompileStartTime -> failedCompileStartTime

-- Rebuilds the record, because updating the 'server' field would be ambiguous
-- with 'DevUrls'.
recordServerStatus :: ServerStatus -> DevStatus -> DevStatus
recordServerStatus serverStatus DevStatus {pid, urls, generatedApp, lastCompileStartedAt} =
  DevStatus {pid, urls, generatedApp, server = serverStatus, lastCompileStartedAt}

isServerUpToDate :: DevStatus -> Bool
isServerUpToDate devStatus = case devStatus.server of
  ServerRunning serverCompileStartTime ->
    devStatus.generatedApp == UpToDate
      && maybe True (serverCompileStartTime >=) devStatus.lastCompileStartedAt
  _ -> False
