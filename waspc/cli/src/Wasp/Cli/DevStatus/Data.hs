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
import Wasp.Cli.WatcherEvent (WatcherEvent, generatedAppStatusAfter)
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))

-- | Describes the running `wasp dev` session.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

instance Inspectable DevStatus where
  inspect devStatus =
    [ InspectionEntry "wasp dev" [("PID", show devStatus.pid)],
      InspectionEntry "Generated app" [("Status", showGeneratedAppStatus devStatus.generatedApp)]
    ]
      ++ maybe [] inspect devStatus.urls
    where
      showGeneratedAppStatus Compiling = "Compiling"
      showGeneratedAppStatus UpToDate = "Up to date"
      showGeneratedAppStatus CompilationFailed = "Compilation failed"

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
recordWatcherEvent watcherEvent devStatus = case generatedAppStatusAfter watcherEvent of
  Just generatedAppStatus -> devStatus {generatedApp = generatedAppStatus}
  Nothing -> devStatus
