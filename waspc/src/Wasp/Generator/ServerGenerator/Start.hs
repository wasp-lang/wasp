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
import Control.Monad (join, when)
import Control.Monad.IO.Class (liftIO)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Void (Void)
import StrongPath (Abs, Dir, File', Path', Rel, (</>))
import System.Exit (ExitCode (..))
import UnliftIO.Async qualified as UnliftIO
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.NodeCommand qualified as NodeCommand
import Wasp.Generator.ServerGenerator.Common qualified as Common
import Wasp.Generator.ServerGenerator.NodeCommands qualified as ServerNodeCommands
import Wasp.Generator.ServerGenerator.RunConfig (makeEnvVars)
import Wasp.Generator.ServerGenerator.ServerEffect (ServerEffect (..), classifyServerEffect)
import Wasp.Generator.ServerGenerator.ServerStatus
  ( CompileStartTime,
    ServerLifecycleEvent (..),
    ServerStatus,
    initialServerStatus,
    transitionServerStatus,
  )
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath)
import Wasp.Job qualified as J
import Wasp.Project.Common (WaspProjectDir, waspProjectDirFromGeneratedAppDir)
import Wasp.Project.RunConfig (ProjectRunConfig)
import Wasp.Util.IO.Process (OutputStream (..))

-- We disable this lint because we use it for clarity here, because it is
-- complex code:
{- HLINT ignore startServerWithLifecycleEvents "Redundant return" -}

-- | Bundles and runs the development server, and then keeps it up to date with
-- the compiles sent to the inbox. Never finishes by itself.
--
-- Calls @onServerStatus@ whenever the server's status changes.
--
-- The server starts with @initialProjectRunConfig@, and each later server
-- starts with the run config of the latest compile. The server gets its env vars
-- from the run config, so a compile that changes it restarts the server.
startServer :: (ServerStatus -> IO ()) -> ProjectRunConfig -> Path' Abs (Dir GeneratedAppDir) -> ServerInbox -> J.Job Void
startServer onServerStatus initialProjectRunConfig generatedAppDir inbox = do
  serverStatusMVar <- liftIO $ newMVar Nothing
  let onLifecycleEvent event =
        liftIO $ modifyMVar_ serverStatusMVar $ \maybeCurrentStatus -> do
          let currentStatus = fromMaybe initialServerStatus maybeCurrentStatus
              nextStatus = transitionServerStatus event currentStatus
          when (maybeCurrentStatus /= Just nextStatus) $
            onServerStatus nextStatus
          return $ Just nextStatus
  startServerWithLifecycleEvents onLifecycleEvent initialProjectRunConfig generatedAppDir inbox

startServerWithLifecycleEvents :: (ServerLifecycleEvent -> J.Job ()) -> ProjectRunConfig -> Path' Abs (Dir GeneratedAppDir) -> ServerInbox -> J.Job Void
startServerWithLifecycleEvents onLifecycleEvent initialProjectRunConfig generatedAppDir inbox = do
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
        StopServer -> onLifecycleEvent ServerCompileFailed >> waitForChanges
        ApplyServerEffect compileStartTime projectRunConfig compileServerEffect ->
          case serverEffectOnRunningServer runningServerRunConfig projectRunConfig compileServerEffect of
            RebundleAndRestartServer -> bundleAndRunServer compileStartTime projectRunConfig rebundleOnNextCompile
            RestartServer -> restartServer compileStartTime projectRunConfig
            NoChange -> onLifecycleEvent (ServerUpToDate compileStartTime) >> produceNextServerJob server upToDateServerRunConfig
      where
        rebundleOnNextCompile =
          -- The current server keeps running meanwhile.
          produceNextServerJob server Nothing

    -- No server runs until the next successful compile, which bundles and
    -- starts it.
    waitForChanges :: J.Job (J.Job Void)
    waitForChanges = return $ printWaitingForChanges >> runUntilReplaced noServer Nothing

    restartServer :: CompileStartTime -> ProjectRunConfig -> J.Job (J.Job Void)
    restartServer compileStartTime projectRunConfig = onLifecycleEvent ServerUpdateStarted >> printUpdatingServer >> runServer compileStartTime projectRunConfig

    -- If files change while bundling, the bundle is out of date, so it's
    -- interrupted.
    bundleAndRunServer compileStartTime projectRunConfig onFileChangeInterruption =
      onLifecycleEvent ServerUpdateStarted
        >> printUpdatingServer
        >> J.race (liftIO $ waitForFileChangeSince compileStartTime) bundle
        >>= \case
          Right ExitSuccess -> runServer compileStartTime projectRunConfig
          Right (ExitFailure _) -> onLifecycleEvent ServerBundleFailed >> waitForChanges
          Left () -> onFileChangeInterruption

    runServer :: CompileStartTime -> ProjectRunConfig -> J.Job (J.Job Void)
    runServer compileStartTime projectRunConfig =
      return $
        onLifecycleEvent (ServerStarted compileStartTime)
          >> runUntilReplaced (runServerProcess projectRunConfig) (Just projectRunConfig)

    noServer :: J.Job ()
    noServer = return ()

    -- Waits for compiles that `startServer` hasn't handled yet, and returns
    -- what they require of the server.
    takeServerUpdate :: J.Job ServerUpdate
    takeServerUpdate = liftIO $ do
      atomically $ writeTVar inbox.isWaitingForCompiles True
      atomically $
        swapTVar inbox.pendingCompiles [] >>= \pendingCompiles -> case nonEmpty pendingCompiles of
          Nothing -> retry
          Just compiles -> do
            writeTVar inbox.isWaitingForCompiles False
            return $ serverUpdateFor compiles

    waitForFileChangeSince :: CompileStartTime -> IO ()
    waitForFileChangeSince time =
      atomically $ readTVar inbox.lastFileChange >>= check . (>= Just time)

    runServerProcess :: ProjectRunConfig -> J.Job ()
    runServerProcess projectRunConfig = do
      exitCode <- J.fromProc (serverProcess projectRunConfig)
      onLifecycleEvent $ ServerExited exitCode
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
  SuccessfulCompile projectRunConfig changes -> ApplyServerEffect changes.compileStartTime projectRunConfig $ maximum $ compileServerEffect <$> compiles
  where
    compileServerEffect :: CompileOutcome -> ServerEffect
    compileServerEffect = \case
      -- Handled on its own, a failed compile would have stopped the server, and
      -- the next successful one would have bundled it again.
      FailedCompile -> RebundleAndRestartServer
      SuccessfulCompile _ changes -> classifyServerEffect changes.changedProjectFiles changes.changedGeneratedAppPaths

newServerInbox :: IO ServerInbox
newServerInbox = ServerInbox <$> newTVarIO [] <*> newTVarIO Nothing <*> newTVarIO False

notifyServer :: ServerInbox -> ServerEvent -> IO ()
notifyServer inbox = \case
  FilesChanged changeTime ->
    atomically $ modifyTVar' inbox.lastFileChange (max $ Just changeTime)
  Compiled compileOutcome ->
    atomically $ modifyTVar' inbox.pendingCompiles (compileOutcome :)

-- | Returns once `startServer` has handled all the compiles it was notified
-- about, and is waiting for more. For tests, which otherwise couldn't tell when
-- a compile that changes nothing has been handled.
waitUntilCompilesHandled :: ServerInbox -> IO ()
waitUntilCompilesHandled inbox = atomically $ do
  isWaitingForCompiles <- readTVar inbox.isWaitingForCompiles
  pendingCompiles <- readTVar inbox.pendingCompiles
  check $ isWaitingForCompiles && null pendingCompiles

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
    compileStartTime :: CompileStartTime,
    changedProjectFiles :: [Path' (Rel WaspProjectDir) File'],
    changedGeneratedAppPaths :: [ChangedGeneratedAppPath]
  }

data ServerUpdate
  = StopServer
  | -- | With the start time and run config of the latest compile, and the
    -- strongest effect among the compiles.
    ApplyServerEffect CompileStartTime ProjectRunConfig ServerEffect

data ServerInbox = ServerInbox
  { -- | The compiles that `startServer` hasn't handled yet, newest first.
    pendingCompiles :: TVar [CompileOutcome],
    -- | Bundles of compiles that started before it are out of date.
    lastFileChange :: TVar (Maybe UTCTime),
    -- | Whether `startServer` is waiting for compiles, having handled the
    -- previous ones.
    isWaitingForCompiles :: TVar Bool
  }
