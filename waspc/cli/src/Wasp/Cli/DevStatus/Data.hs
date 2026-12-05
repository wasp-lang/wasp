{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    makeInitialDevStatus,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
    isServerUpToDate,
  )
where

import Data.Aeson (FromJSON, ToJSON (..), defaultOptions, genericToJSON)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), startingGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.WatcherEvent (WatcherEvent (..), generatedAppStatusAfter)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..), initialServerStatus)
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Util (jsonSet)

-- | Describes the running `wasp start` session.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: ServerStatus,
    -- | 'Nothing' until the first successful recompile.
    lastSuccessfulCompileStartedAt :: Maybe UTCTime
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
      InspectionEntry "Generated app" [("Status", showGeneratedAppStatus devStatus.generatedApp)],
      InspectionEntry "Server" $
        [ ("Status", showServerStatus devStatus.server),
          ("Up to date", showYesNo $ isServerUpToDate devStatus)
        ]
          ++ serverDownReasonRows devStatus.server
    ]
      ++ maybe [] inspect devStatus.urls
    where
      showGeneratedAppStatus Compiling = "Compiling"
      showGeneratedAppStatus UpToDate = "Up to date"
      showGeneratedAppStatus CompilationFailed = "Compilation failed"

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

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      urls = Nothing,
      generatedApp = startingGeneratedAppStatus,
      server = initialServerStatus,
      lastSuccessfulCompileStartedAt = Nothing
    }

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordWatcherEvent :: WatcherEvent -> DevStatus -> DevStatus
recordWatcherEvent watcherEvent devStatus = case watcherEvent of
  Compiled (SuccessfulCompile _ compileChanges) -> withGeneratedAppStatus {lastSuccessfulCompileStartedAt = Just $ _compileStartTime compileChanges}
  _ -> withGeneratedAppStatus
  where
    withGeneratedAppStatus = case generatedAppStatusAfter watcherEvent of
      Just generatedAppStatus -> devStatus {generatedApp = generatedAppStatus}
      Nothing -> devStatus

recordServerStatus :: ServerStatus -> DevStatus -> DevStatus
recordServerStatus serverStatus devStatus = devStatus {server = serverStatus}

isServerUpToDate :: DevStatus -> Bool
isServerUpToDate devStatus = case devStatus.server of
  ServerRunning serverCompileStartTime ->
    devStatus.generatedApp == UpToDate
      && maybe True (serverCompileStartTime >=) devStatus.lastSuccessfulCompileStartedAt
  _ -> False
