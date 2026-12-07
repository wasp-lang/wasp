module Wasp.Cli.DevStatus.Session
  ( DevSession (..),
    makeInitialDevSession,
    toDevStatus,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
  )
where

import Data.Time.Clock (UTCTime)
import Wasp.Cli.DevStatus.Data
  ( DevServerState (..),
    DevServerStatus (..),
    DevStatus (DevStatus),
  )
import qualified Wasp.Cli.DevStatus.Data as Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), startingGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.WatcherEvent (WatcherEvent (..), generatedAppStatusAfter)
import qualified Wasp.Generator.ServerGenerator.ServerStatus as ServerStatus
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))

-- | Internal in-memory state of the running `wasp dev` session.
-- Keeps the compile timestamps needed to derive `server.upToDate` without
-- exposing them in the public 'DevStatus' snapshot.
data DevSession = DevSession
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: ServerStatus.ServerStatus,
    -- | 'Nothing' until the first successful recompile.
    lastSuccessfulCompileStartedAt :: Maybe UTCTime
  }
  deriving (Show, Eq)

makeInitialDevSession :: WaspProcessId -> DevSession
makeInitialDevSession pid =
  DevSession
    { pid,
      urls = Nothing,
      generatedApp = startingGeneratedAppStatus,
      server = ServerStatus.initialServerStatus,
      lastSuccessfulCompileStartedAt = Nothing
    }

toDevStatus :: DevSession -> DevStatus
toDevStatus devSession =
  DevStatus
    { Data.pid = devSession.pid,
      Data.urls = devSession.urls,
      Data.generatedApp = devSession.generatedApp,
      Data.server =
        DevServerStatus
          { state = toDevServerState devSession.server,
            upToDate = isServerUpToDate devSession
          }
    }
  where
    toDevServerState (ServerStatus.ServerRunning _) = ServerRunning
    toDevServerState ServerStatus.ServerUpdating = ServerUpdating
    toDevServerState (ServerStatus.ServerDown downReason) = ServerDown downReason

    isServerUpToDate s = case s.server of
      ServerStatus.ServerRunning serverCompileStartTime ->
        s.generatedApp == UpToDate
          && maybe True (serverCompileStartTime >=) s.lastSuccessfulCompileStartedAt
      _ -> False

recordDevUrls :: DevUrls -> DevSession -> DevSession
recordDevUrls devUrls devSession = devSession {urls = Just devUrls}

recordWatcherEvent :: WatcherEvent -> DevSession -> DevSession
recordWatcherEvent watcherEvent devSession = case watcherEvent of
  Compiled (SuccessfulCompile _ compileChanges) ->
    withGeneratedAppStatus {lastSuccessfulCompileStartedAt = Just $ _compileStartTime compileChanges}
  _ -> withGeneratedAppStatus
  where
    withGeneratedAppStatus = case generatedAppStatusAfter watcherEvent of
      Just generatedAppStatus -> devSession {generatedApp = generatedAppStatus}
      Nothing -> devSession

recordServerStatus :: ServerStatus.ServerStatus -> DevSession -> DevSession
recordServerStatus serverStatus devSession = devSession {server = serverStatus}
