{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    DevUrls (..),
    makeDevUrls,
    makeInitialDevStatus,
    recordDevUrls,
    recordWatcherStatus,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import GHC.Generics (Generic)
import Network.URI (URI, parseURI)
import Wasp.Cli.ProjectLock.Data (WaspProcessId, WatcherStatus (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util.Network.URI (showUri)

-- | Describes the running `wasp start` session.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    compiler :: WatcherStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

instance Inspectable DevStatus where
  inspect devStatus =
    [ InspectionEntry
        "Dev session"
        [ ("PID", show devStatus.pid),
          ("Compiler", showWatcherStatus devStatus.compiler),
          ("Client URL", showDevUrl (.client)),
          ("Server URL", showDevUrl (.server))
        ]
    ]
    where
      showDevUrl getUrl = maybe "(not known yet)" (showUri . getUrl) devStatus.urls

showWatcherStatus :: WatcherStatus -> String
showWatcherStatus Compiling = "Compiling"
showWatcherStatus UpToDate = "Up to date"
showWatcherStatus CompilationFailed = "Compilation failed"

data DevUrls = DevUrls
  { client :: URI,
    server :: URI
  }
  deriving (Show, Eq)

instance ToJSON DevUrls where
  toJSON devUrls =
    object
      [ "client" .= showUri devUrls.client,
        "server" .= showUri devUrls.server
      ]

instance FromJSON DevUrls where
  parseJSON = withObject "DevUrls" $ \devUrls ->
    DevUrls
      <$> (parseUri =<< devUrls .: "client")
      <*> (parseUri =<< devUrls .: "server")

parseUri :: String -> Parser URI
parseUri uriString =
  maybe (fail $ "Invalid URL: " ++ uriString) return $ parseURI uriString

makeDevUrls :: ProjectRunConfig -> DevUrls
makeDevUrls projectRunConfig =
  DevUrls
    { client = projectRunConfig.clientUrl,
      server = projectRunConfig.serverUrl
    }

-- | `wasp start` begins with the initial compile, so it starts as 'Compiling'.
makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      urls = Nothing,
      compiler = Compiling
    }

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordWatcherStatus :: WatcherStatus -> DevStatus -> DevStatus
recordWatcherStatus watcherStatus devStatus = devStatus {compiler = watcherStatus}
