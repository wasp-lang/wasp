{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    DevUrls (..),
    makeDevUrls,
    makeInitialDevStatus,
    recordDevUrls,
    recordWatcherEvent,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Network.URI (URI)
import Wasp.Cli.ProjectLock.Data (WaspProcessId, WatcherStatus (..), startingWatcherStatus)
import Wasp.Cli.WatcherEvent (WatcherEvent, watcherStatusAfter)
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util.Network.URI (showUri)

-- | Describes the running `wasp start` session.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: WatcherStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

instance Inspectable DevStatus where
  inspect devStatus =
    [ InspectionEntry "wasp start" [("PID", show devStatus.pid)],
      InspectionEntry "Generated app" [("Status", showWatcherStatus devStatus.generatedApp)]
    ]
      ++ maybe [] inspect devStatus.urls
    where
      showWatcherStatus Compiling = "Compiling"
      showWatcherStatus UpToDate = "Up to date"
      showWatcherStatus CompilationFailed = "Compilation failed"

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
      generatedApp = startingWatcherStatus
    }

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordWatcherEvent :: WatcherEvent -> DevStatus -> DevStatus
recordWatcherEvent watcherEvent devStatus = case watcherStatusAfter watcherEvent of
  Just watcherStatus -> devStatus {generatedApp = watcherStatus}
  Nothing -> devStatus
