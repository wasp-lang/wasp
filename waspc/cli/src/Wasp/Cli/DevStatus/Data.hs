{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    DevServerStatus (..),
    DevServerState (..),
    DevStatusState (..),
    makeInitialDevStatus,
    makeInitialDevStatusState,
    toDevStatus,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
  )
where

import Data.Aeson (FromJSON (..), Object, ToJSON (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Pair, Parser)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), startingGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.WatcherEvent (WatcherEvent (..), generatedAppStatusAfter)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..))
import qualified Wasp.Generator.ServerGenerator.ServerStatus as ServerStatus
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))

-- | Public snapshot of the running `wasp dev` session, written to
-- `dev-status.json` and printed by `wasp show status`.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: DevServerStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data DevServerStatus = DevServerStatus
  { state :: DevServerState,
    upToDate :: Bool
  }
  deriving (Show, Eq)

data DevServerState
  = ServerRunning
  | ServerUpdating
  | ServerDown ServerDownReason
  deriving (Show, Eq)

instance ToJSON DevServerStatus where
  toJSON serverStatus =
    object $ statePairs serverStatus.state ++ ["upToDate" .= serverStatus.upToDate]
    where
      statePairs :: DevServerState -> [Pair]
      statePairs = \case
        ServerRunning -> [statusPair "Running"]
        ServerUpdating -> [statusPair "Updating"]
        ServerDown downReason -> statusPair "Down" : downReasonPairs downReason

      statusPair :: String -> Pair
      statusPair = ("status" .=)

      downReasonPairs = \case
        CompileFailed -> [reasonPair "CompileFailed"]
        BundleFailed -> [reasonPair "BundleFailed"]
        ProcessExited exitCode -> [reasonPair "ProcessExited", "exitCode" .= exitCodeToInt exitCode]

      reasonPair :: String -> Pair
      reasonPair = ("reason" .=)

instance FromJSON DevServerStatus where
  parseJSON = withObject "DevServerStatus" $ \serverObj -> do
    state <- parseState serverObj
    upToDate <- serverObj .: "upToDate"
    return DevServerStatus {state, upToDate}
    where
      parseState :: Object -> Parser DevServerState
      parseState serverObj =
        (serverObj .: "status" :: Parser String) >>= \case
          "Running" -> return ServerRunning
          "Updating" -> return ServerUpdating
          "Down" -> ServerDown <$> parseDownReason serverObj
          status -> fail $ "Unknown server status: " ++ status

      parseDownReason :: Object -> Parser ServerDownReason
      parseDownReason serverObj =
        (serverObj .: "reason" :: Parser String) >>= \case
          "CompileFailed" -> return CompileFailed
          "BundleFailed" -> return BundleFailed
          "ProcessExited" -> ProcessExited . intToExitCode <$> serverObj .: "exitCode"
          reason -> fail $ "Unknown server down reason: " ++ reason

instance Inspectable DevStatus where
  inspect devStatus =
    [ InspectionEntry "wasp dev" [("PID", show devStatus.pid)],
      InspectionEntry "Generated app" [("Status", showGeneratedAppStatus devStatus.generatedApp)],
      InspectionEntry "Server" $
        [ ("Status", showServerState devStatus.server.state),
          ("Up to date", if devStatus.server.upToDate then "Yes" else "No")
        ]
          ++ serverDownReasonRows devStatus.server.state
    ]
      ++ maybe [] inspect devStatus.urls
    where
      showGeneratedAppStatus Compiling = "Compiling"
      showGeneratedAppStatus UpToDate = "Up to date"
      showGeneratedAppStatus CompilationFailed = "Compilation failed"

      showServerState ServerRunning = "Running"
      showServerState ServerUpdating = "Updating"
      showServerState (ServerDown _) = "Down"

      serverDownReasonRows (ServerDown downReason) = [("Reason", showServerDownReason downReason)]
      serverDownReasonRows _ = []

      showServerDownReason CompileFailed = "Compilation failed"
      showServerDownReason BundleFailed = "Bundling failed"
      showServerDownReason (ProcessExited ExitSuccess) = "Process exited"
      showServerDownReason (ProcessExited (ExitFailure code)) = "Process exited with code " ++ show code

-- | In-memory state tracked by `wasp dev`. Keeps compile timestamps needed to
-- derive whether the server is up to date without exposing them in 'DevStatus'.
data DevStatusState = DevStatusState
  { sessionPid :: WaspProcessId,
    sessionUrls :: Maybe DevUrls,
    sessionGeneratedApp :: GeneratedAppStatus,
    sessionServer :: ServerStatus.ServerStatus,
    -- | 'Nothing' until the first successful recompile.
    lastSuccessfulCompileStartedAt :: Maybe UTCTime
  }
  deriving (Show, Eq)

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus = toDevStatus . makeInitialDevStatusState

makeInitialDevStatusState :: WaspProcessId -> DevStatusState
makeInitialDevStatusState sessionPid =
  DevStatusState
    { sessionPid,
      sessionUrls = Nothing,
      sessionGeneratedApp = startingGeneratedAppStatus,
      sessionServer = ServerStatus.initialServerStatus,
      lastSuccessfulCompileStartedAt = Nothing
    }

toDevStatus :: DevStatusState -> DevStatus
toDevStatus devStatusState =
  DevStatus
    { pid = devStatusState.sessionPid,
      urls = devStatusState.sessionUrls,
      generatedApp = devStatusState.sessionGeneratedApp,
      server =
        DevServerStatus
          { state = toDevServerState devStatusState.sessionServer,
            upToDate = isServerUpToDate devStatusState
          }
    }
  where
    toDevServerState (ServerStatus.ServerRunning _) = ServerRunning
    toDevServerState ServerStatus.ServerUpdating = ServerUpdating
    toDevServerState (ServerStatus.ServerDown downReason) = ServerDown downReason

    isServerUpToDate s = case s.sessionServer of
      ServerStatus.ServerRunning serverCompileStartTime ->
        s.sessionGeneratedApp == UpToDate
          && maybe True (serverCompileStartTime >=) s.lastSuccessfulCompileStartedAt
      _ -> False

recordDevUrls :: DevUrls -> DevStatusState -> DevStatusState
recordDevUrls devUrls devStatusState = devStatusState {sessionUrls = Just devUrls}

recordWatcherEvent :: WatcherEvent -> DevStatusState -> DevStatusState
recordWatcherEvent watcherEvent devStatusState = case watcherEvent of
  Compiled (SuccessfulCompile _ compileChanges) -> withGeneratedAppStatus {lastSuccessfulCompileStartedAt = Just $ _compileStartTime compileChanges}
  _ -> withGeneratedAppStatus
  where
    withGeneratedAppStatus = case generatedAppStatusAfter watcherEvent of
      Just generatedAppStatus -> devStatusState {sessionGeneratedApp = generatedAppStatus}
      Nothing -> devStatusState

recordServerStatus :: ServerStatus.ServerStatus -> DevStatusState -> DevStatusState
recordServerStatus serverStatus devStatusState = devStatusState {sessionServer = serverStatus}

exitCodeToInt :: ExitCode -> Int
exitCodeToInt = \case
  ExitSuccess -> 0
  ExitFailure code -> code

intToExitCode :: Int -> ExitCode
intToExitCode = \case
  0 -> ExitSuccess
  code -> ExitFailure code
