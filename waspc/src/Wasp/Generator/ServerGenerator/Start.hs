module Wasp.Generator.ServerGenerator.Start
  ( ServerEvent (..),
    CompileOutcome (..),
    CompileChanges (..),
    ServerInbox,
    newServerInbox,
    notifyServer,
    waitUntilCompilesHandled,
    startServer,
  )
where

import Control.Concurrent.MVar (modifyMVar_, newMVar)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, retry, swapTVar, writeTVar)
import Control.Monad (join)
import Control.Monad.IO.Class (liftIO)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Void (Void)
import StrongPath (Abs, Dir, File', Path', Rel, (</>))
import System.Exit (ExitCode (..))
import qualified UnliftIO.Async as UnliftIO
import Wasp.Generator.Common (GeneratedAppDir)
import qualified Wasp.Generator.NodeCommand as NodeCommand
import qualified Wasp.Generator.ServerGenerator.Common as Common
import qualified Wasp.Generator.ServerGenerator.NodeCommands as ServerNodeCommands
import Wasp.Generator.ServerGenerator.RunConfig (makeEnvVars)
import Wasp.Generator.ServerGenerator.ServerEffect (ServerEffect (..), classifyServerEffect)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..), initialServerStatus)
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath)
import qualified Wasp.Job as J
import Wasp.Project.Common (WaspProjectDir, waspProjectDirFromGeneratedAppDir)
import Wasp.Project.RunConfig (ProjectRunConfig)
import Wasp.Util.IO.Process (OutputStream (..))

-- We disable this lint because we use it for clarity here, because it is
-- complex code:
{- HLINT ignore controlServer "Redundant return" -}

-- | Bundles and runs the development server, and then keeps it up to date with
-- the compiles sent to the inbox. Never finishes by itself.
--
-- The server starts with @initialProjectRunConfig@, and each later server
-- starts with the run config of the latest compile. The server gets its env vars
-- from the run config, so a compile that changes it restarts the server.
startServer :: (ServerStatus -> IO ()) -> ProjectRunConfig -> Path' Abs (Dir GeneratedAppDir) -> ServerInbox -> J.Job Void
startServer onServerStatus initialProjectRunConfig generatedAppDir inbox = do
  serverStatusVar <- liftIO $ newMVar initialServerStatus
  let reportLifecycleEvent event =
        liftIO $ modifyMVar_ serverStatusVar $ \currentStatus -> do
          let nextStatus = transitionServerStatus event currentStatus
          onServerStatus nextStatus
          return nextStatus
  controlServer reportLifecycleEvent initialProjectRunConfig generatedAppDir inbox

controlServer :: (ServerLifecycleEvent -> J.Job ()) -> ProjectRunConfig -> Path' Abs (Dir GeneratedAppDir) -> ServerInbox -> J.Job Void
controlServer reportLifecycleEvent initialProjectRunConfig generatedAppDir inbox = do
  startTime <- liftIO getCurrentTime
  join $ bundleAndRunServer startTime initialProjectRunConfig $ return $ runUntilReplaced noServer Nothing
  where
    -- Runs the server job, and handles compiles until it has to be replaced.
    -- `withAsync` waits for the server job to stop, and the server process to
    -- exit with it, before the next job starts, so that the port is free.
    --
    -- @upToDateServerRunConfig@ is the run config the server job started with,
    -- if it runs an up-to-date bundle.
    runUntilReplaced :: J.Job () -> Maybe ProjectRunConfig -> J.Job Void
    runUntilReplaced currentServerJob upToDateServerRunConfig =
      join $ UnliftIO.withAsync currentServerJob $ \server -> do
        UnliftIO.link server -- Rethrows the server job's exception.
        nextServerJob <- produceNextServerJob server upToDateServerRunConfig
        return nextServerJob

    -- Handles compiles while the server job keeps running. Returns the `Job` to
    -- switch to.
    produceNextServerJob :: UnliftIO.Async () -> Maybe ProjectRunConfig -> J.Job (J.Job Void)
    produceNextServerJob server upToDateServerRunConfig = do
      serverUpdate <- takeServerUpdate

      isServerRunning <- isNothing <$> UnliftIO.poll server
      let runningServerRunConfig = if isServerRunning then upToDateServerRunConfig else Nothing

      case serverUpdate of
        StopServer -> reportLifecycleEvent ServerCompileFailed >> waitForChanges
        ApplyServerEffect compileStartTime projectRunConfig compileServerEffect ->
          case serverEffectOnRunningServer runningServerRunConfig projectRunConfig compileServerEffect of
            RebundleAndRestartServer -> bundleAndRunServer compileStartTime projectRunConfig rebundleOnNextCompile
            RestartServer -> restartServer compileStartTime projectRunConfig
            NoChange -> reportLifecycleEvent (RunningServerUpToDate compileStartTime) >> produceNextServerJob server upToDateServerRunConfig
      where
        rebundleOnNextCompile =
          -- The current server keeps running meanwhile.
          produceNextServerJob server Nothing

    -- No server runs until the next successful compile, which bundles and
    -- starts it.
    waitForChanges :: J.Job (J.Job Void)
    waitForChanges = return $ printWaitingForChanges >> runUntilReplaced noServer Nothing

    restartServer :: UTCTime -> ProjectRunConfig -> J.Job (J.Job Void)
    restartServer compileStartTime projectRunConfig = reportLifecycleEvent UpdateStarted >> printUpdatingServer >> runServer compileStartTime projectRunConfig

    -- If files change while bundling, the bundle is out of date, so it's
    -- interrupted.
    bundleAndRunServer compileStartTime projectRunConfig onFileChangeInterruption =
      reportLifecycleEvent UpdateStarted
        >> printUpdatingServer
        >> J.race (liftIO $ waitForFileChangeSince compileStartTime) bundle
        >>= \case
          Right ExitSuccess -> runServer compileStartTime projectRunConfig
          Right (ExitFailure _) -> reportLifecycleEvent ServerBundleFailed >> waitForChanges
          Left () -> onFileChangeInterruption

    runServer :: UTCTime -> ProjectRunConfig -> J.Job (J.Job Void)
    runServer compileStartTime projectRunConfig =
      return $
        reportLifecycleEvent (ServerStarted compileStartTime)
          >> runUntilReplaced (runServerProcess projectRunConfig) (Just projectRunConfig)

    noServer :: J.Job ()
    noServer = return ()

    -- Waits for compiles that `startServer` hasn't handled yet, and returns
    -- what they require of the server.
    takeServerUpdate :: J.Job ServerUpdate
    takeServerUpdate = liftIO $ do
      atomically $ writeTVar (_isWaitingForCompiles inbox) True
      atomically $
        swapTVar (_pendingCompiles inbox) [] >>= \pendingCompiles -> case nonEmpty pendingCompiles of
          Nothing -> retry
          Just compiles -> do
            writeTVar (_isWaitingForCompiles inbox) False
            return $ serverUpdateFor compiles

    waitForFileChangeSince :: UTCTime -> IO ()
    waitForFileChangeSince time =
      atomically $ readTVar (_lastFileChange inbox) >>= check . (>= Just time)

    runServerProcess :: ProjectRunConfig -> J.Job ()
    runServerProcess projectRunConfig = do
      exitCode <- J.fromProc (serverProcess projectRunConfig)
      reportLifecycleEvent $ ServerExited exitCode
      reportServerExit exitCode
      printWaitingForChanges

    printUpdatingServer :: J.Job ()
    printUpdatingServer =
      J.emitOutput Stdout "Updating server...\n"

    printWaitingForChanges :: J.Job ()
    printWaitingForChanges =
      J.emitOutput Stdout "Waiting for file changes before starting the server...\n"

    bundle :: J.Job ExitCode
    bundle =
      J.fromProc (NodeCommand.proc serverDir ServerNodeCommands.typeCheckServer)
        `J.andThen` J.fromProc (NodeCommand.proc serverDir ServerNodeCommands.bundleServer)

    serverProcess :: ProjectRunConfig -> J.CreateJobProcess
    serverProcess projectRunConfig =
      J.addEnvVarsOverride (("NODE_ENV", "development") : makeEnvVars projectRunConfig) $
        NodeCommand.proc waspProjectDir ServerNodeCommands.runServer

    serverDir = generatedAppDir </> Common.serverRootDirInGeneratedAppDir
    waspProjectDir = generatedAppDir </> waspProjectDirFromGeneratedAppDir

-- | What the running server needs, given the run config it started with (if
-- it's up to date), for a compile with the given run config and effect.
serverEffectOnRunningServer :: Maybe ProjectRunConfig -> ProjectRunConfig -> ServerEffect -> ServerEffect
serverEffectOnRunningServer runningServerRunConfig compileRunConfig compileServerEffect =
  case runningServerRunConfig of
    -- No up-to-date server is running, so it needs a fresh bundle.
    Nothing -> RebundleAndRestartServer
    -- The server gets its env vars from the run config, so it has to restart to
    -- get the new ones.
    Just serverRunConfig
      | serverRunConfig /= compileRunConfig -> max RestartServer compileServerEffect
      | otherwise -> compileServerEffect

-- | What the compiles that `startServer` hasn't handled yet, newest first,
-- require of the server.
serverUpdateFor :: NonEmpty CompileOutcome -> ServerUpdate
serverUpdateFor compiles@(latestCompile :| _) = case latestCompile of
  FailedCompile -> StopServer
  SuccessfulCompile projectRunConfig changes -> ApplyServerEffect (_compileStartTime changes) projectRunConfig $ maximum $ compileServerEffect <$> compiles
  where
    compileServerEffect :: CompileOutcome -> ServerEffect
    compileServerEffect = \case
      -- Handled on its own, a failed compile would have stopped the server, and
      -- the next successful one would have bundled it again.
      FailedCompile -> RebundleAndRestartServer
      SuccessfulCompile _ changes -> classifyServerEffect (_changedProjectFiles changes) (_changedGeneratedAppPaths changes)

newServerInbox :: IO ServerInbox
newServerInbox = ServerInbox <$> newTVarIO [] <*> newTVarIO Nothing <*> newTVarIO False

notifyServer :: ServerInbox -> ServerEvent -> IO ()
notifyServer inbox = \case
  FilesChanged changeTime ->
    atomically $ modifyTVar' (_lastFileChange inbox) (max $ Just changeTime)
  Compiled compileOutcome ->
    atomically $ modifyTVar' (_pendingCompiles inbox) (compileOutcome :)

-- | Returns once `startServer` has handled all the compiles it was notified
-- about, and is waiting for more. For tests, which otherwise couldn't tell when
-- a compile that changes nothing has been handled.
waitUntilCompilesHandled :: ServerInbox -> IO ()
waitUntilCompilesHandled inbox = atomically $ do
  isWaitingForCompiles <- readTVar $ _isWaitingForCompiles inbox
  pendingCompiles <- readTVar $ _pendingCompiles inbox
  check $ isWaitingForCompiles && null pendingCompiles

data ServerLifecycleEvent
  = UpdateStarted
  | ServerStarted UTCTime
  | RunningServerUpToDate UTCTime
  | ServerCompileFailed
  | ServerBundleFailed
  | ServerExited ExitCode

transitionServerStatus :: ServerLifecycleEvent -> ServerStatus -> ServerStatus
transitionServerStatus event currentStatus = case (event, currentStatus) of
  (UpdateStarted, _) -> ServerUpdating
  (ServerStarted compileStartTime, _) -> ServerRunning compileStartTime
  (ServerCompileFailed, _) -> ServerDown CompileFailed
  (ServerBundleFailed, _) -> ServerDown BundleFailed
  -- Only a running server moves to a newer compile or goes down on exit:
  --   - A crashed server's job can still be finishing when a NoChange compile arrives.
  --   - While bundling a replacement (ServerUpdating), the old process exiting is already handled.
  (RunningServerUpToDate compileStartTime, ServerRunning _) -> ServerRunning compileStartTime
  (ServerExited exitCode, ServerRunning _) -> ServerDown $ ProcessExited exitCode
  (_, otherStatus) -> otherStatus

reportServerExit :: ExitCode -> J.Job ()
reportServerExit = \case
  ExitSuccess -> J.emitOutput Stdout "Server process exited.\n"
  ExitFailure code -> J.emitOutput Stderr $ T.pack $ "Server process exited with code " <> show code <> ".\n"

data ServerEvent
  = -- | Interrupts the bundling for any compile that started before the change.
    FilesChanged UTCTime
  | -- | Queues the compile for `startServer`, which handles it, together
    -- with any others queued in the meantime, once it's done bundling.
    Compiled CompileOutcome

data CompileOutcome
  = SuccessfulCompile ProjectRunConfig CompileChanges
  | FailedCompile

data CompileChanges = CompileChanges
  { -- | Changes from this time on aren't part of the compile.
    _compileStartTime :: UTCTime,
    _changedProjectFiles :: [Path' (Rel WaspProjectDir) File'],
    _changedGeneratedAppPaths :: [ChangedGeneratedAppPath]
  }

data ServerUpdate
  = StopServer
  | -- | With the start time and run config of the latest compile, and the
    -- strongest effect among the compiles.
    ApplyServerEffect UTCTime ProjectRunConfig ServerEffect

data ServerInbox = ServerInbox
  { -- | The compiles that `startServer` hasn't handled yet, newest first.
    _pendingCompiles :: TVar [CompileOutcome],
    -- | Bundles of compiles that started before it are out of date.
    _lastFileChange :: TVar (Maybe UTCTime),
    -- | Whether `startServer` is waiting for compiles, having handled the
    -- previous ones.
    _isWaitingForCompiles :: TVar Bool
  }
