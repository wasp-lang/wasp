module Wasp.Cli.Command.Dev
  ( dev,
  )
where

import Control.Concurrent.Async (race)
import Control.Concurrent.MVar (MVar, newMVar, tryPutMVar, tryTakeMVar)
import Control.Monad (void, when)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import StrongPath (Abs, Dir, Path', (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec.Valid (isMcpEnabled)
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Call (Arguments)
import Wasp.Cli.Command.Compile (CompileResult (..), compile, compileIO, reportErrorsThenWarnings, reportWarningsThenErrors)
import Wasp.Cli.Command.Db (throwIfDbConnectionNotEstablished)
import Wasp.Cli.Command.Dev.ArgumentsParser (DevArgs (..), devArgsParser)
import Wasp.Cli.Command.Dev.Watch (WatcherEvent (..), watch)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.News (fetchAndListMustSeeNewsIfDue)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevDb (withDevDbIfNeeded)
import Wasp.Cli.DevStatus (DevStatusEvent (..), DevStatusReporter (..))
import Wasp.Cli.DevStatus qualified as DevStatus
import Wasp.Cli.EnvVarWithCtx (addEnvVarsUniqueC)
import Wasp.Cli.EnvVarWithCtx qualified as EnvVarWithCtx
import Wasp.Cli.ProjectLock qualified as ProjectLock
import Wasp.Cli.ProjectLock.Data (WatcherStatus (..))
import Wasp.Cli.ProjectLock.Handle (ProjectLock, setWatcherStatus)
import Wasp.Cli.ProjectPorts (findProjectPorts)
import Wasp.Cli.ProjectRunConfig (makeDevProjectRunConfig, showRunConfigUrls)
import Wasp.Cli.Util.Parser (withArguments)
import Wasp.Generator qualified
import Wasp.Generator.ServerGenerator.RunConfig qualified as ServerGenerator
import Wasp.Generator.ServerGenerator.Start qualified as ServerGenerator.Start
import Wasp.Generator.WebAppGenerator.RunConfig qualified as WebAppGenerator
import Wasp.Message qualified as Msg
import Wasp.Project (CompileError, CompileWarning, compileResultWarningsAndErrors, warnIfDbNeedsMigration)
import Wasp.Project.Common (WaspProjectDir, findFileInWaspProjectDir, generatedAppDirInWaspProjectDir)
import Wasp.Project.Env qualified as Env
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Reporter (Reporter (..), runTaskWithStatusReport)
import Wasp.Util.IO.Process (OutputStream (Stdout))
import Wasp.Util.Network.URI (showUri)

-- | Does initial compile of wasp code and then runs the generated project.
-- It also listens for any file changes and recompiles and restarts generated project accordingly.
dev :: Arguments -> Command ()
dev = withArguments devArgsParser $ \args ->
  ProjectLock.acquireWatcher $ \projectLock ->
    DevStatus.withDevStatusReporting projectLock $ \devStatusReporter -> do
      -- We check for the news only in `wasp dev`, and only periodically,
      -- to avoid being too aggressive. Specifically:
      --   - We don't run it in other `wasp` commands because we don't want to
      --     accidentally trigger news in CI (and `wasp dev` is rarely used in
      --     normal CI, except for maybe e2e testing).
      --   - It would be annoying if news came out at you while you were doing
      --     something like `wasp db migrate-dev`.
      -- Therefore, it's best to keep the periodic news check contained and
      -- expected. This way we know exactly which workflows it could possibly
      -- interrupt (LLMs, CIs, people...).
      console <- getConsole
      liftIO $ fetchAndListMustSeeNewsIfDue console
      InWaspProject waspProjectDir <- require
      let outDir = waspProjectDir </> generatedAppDirInWaspProjectDir

      cliSendMessageC $ Msg.Start "Starting compilation and setup phase. Hold tight..."

      (compileWarnings, appSpec) <- compile

      withDevDbIfNeeded appSpec args.devDbOptions $ do
        ports <- findProjectPorts (args.clientPort, args.serverPort)
        -- The ports and custom URLs stay the same for the whole session, while the
        -- rest of the run config follows the latest compile.
        let makeProjectRunConfig spec = makeDevProjectRunConfig spec ports (args.clientUrl, args.serverUrl)
        projectRunConfig <- liftIO $ makeProjectRunConfig appSpec
        liftIO $ devStatusReporter.recordEvent $ DevUrlsUpdated $ DevStatus.makeDevUrls projectRunConfig
        assertImplicitEnvVarsDontOverrideWaspEnvVars waspProjectDir projectRunConfig

        throwIfDbConnectionNotEstablished projectRunConfig
        dbWarnings <- liftIO $ warnIfDbNeedsMigration console.writeRawOutput appSpec outDir
        let warnings = compileWarnings ++ dbWarnings

        cliSendMessageC $ Msg.Start "Listening for file changes..."
        cliSendMessageC $ Msg.Start "Starting up generated project..."
        cliSendMessageC $ Msg.Info $ showRunConfigUrls appSpec projectRunConfig
        when (isMcpEnabled appSpec)
          $ cliSendMessageC
          $ Msg.Info
          $ " ℹ MCP server: " ++ stripTrailingSlash (showUri projectRunConfig.serverUrl) ++ "/mcp"

        watchOrStartResult <- liftIO $ do
          -- This MVar is used to exchange information between the two processes below running in
          -- parallel, specifically to allow us to pass the results of re-compilation triggered by 'watch'
          -- into the 'onJobsQuietDown' handler used by 'startWebApp'.
          -- This way we can show newest Wasp compile warnings and errors (produced by recompilation triggered by
          -- 'watch') once jobs from 'start' quiet down a bit.
          ongoingCompilationResultMVar <- newMVar (warnings, [])
          serverInbox <- ServerGenerator.Start.newServerInbox
          let watchWaspProjectSource =
                watch waspProjectDir $
                  keepAppInSyncWithProject console waspProjectDir outDir projectLock devStatusReporter ongoingCompilationResultMVar makeProjectRunConfig serverInbox
          let startGeneratedWebApp = Wasp.Generator.start console.writeRawOutput projectRunConfig waspProjectDir outDir serverInbox (onJobsQuietDown console ongoingCompilationResultMVar)
          -- In parallel:
          -- 1. watch for any changes in the Wasp project, be it users wasp code or users JS/HTML/...
          --    code. On any change, Wasp is recompiled (and generated app is re-generated).
          -- 2. start web app in dev mode, which will then also watch for changes but in the generated
          --    code, and will also react to them by restarting the web app.
          -- Both of these should run forever, unless some super serious error happens.
          watchWaspProjectSource `race` startGeneratedWebApp

        case watchOrStartResult of
          Left () -> error "This should never happen, listening for file changes should never end but it did."
          Right startResult -> case startResult of
            Left startError -> throwError $ CommandError "Start failed" startError
            Right () -> error "This should never happen, start should never end but it did."
  where
    stripTrailingSlash = reverse . dropWhile (== '/') . reverse

    onJobsQuietDown :: Console -> MVar ([CompileWarning], [CompileError]) -> IO ()
    onJobsQuietDown console ongoingCompilationResultMVar = do
      -- Once jobs from generated web app quiet down a bit, we print any warnings / errors from the
      -- latest (re)compile that haven't yet been printed in this situation.
      -- This way we ensure that even if web app jobs print a lot of output, users
      -- won't miss wasp compiler warnings and errors, since they will be again printed after all
      -- of that output.
      maybeOngoingCompilationResult <- tryTakeMVar ongoingCompilationResultMVar
      case maybeOngoingCompilationResult of
        Nothing -> return ()
        Just ([], []) -> return ()
        Just (warnings, errors) -> do
          console.writeRawOutput Stdout "\n"
          reportWarningsThenErrors console.reporter (warnings, errors)
          console.writeRawOutput Stdout "\n"

keepAppInSyncWithProject ::
  Console ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir Wasp.Generator.GeneratedAppDir) ->
  ProjectLock ->
  DevStatusReporter ->
  MVar ([CompileWarning], [CompileError]) ->
  (AppSpec -> IO ProjectRunConfig) ->
  ServerGenerator.Start.ServerInbox ->
  WatcherEvent ->
  IO ()
keepAppInSyncWithProject console waspProjectDir outDir projectLock devStatusReporter ongoingCompilationResultMVar makeProjectRunConfig serverInbox = \case
  WatchStarted -> do
    setWatcherStatus projectLock UpToDate
    devStatusReporter.recordEvent CompileSucceeded
  FileChanged changeTime ->
    ServerGenerator.Start.notifyServer serverInbox $ ServerGenerator.Start.FilesChanged changeTime
  ChangesStarted -> do
    setWatcherStatus projectLock Compiling
    devStatusReporter.recordEvent CompileStarted
  ChangesSettled compileStartTime changedProjectFiles ->
    void . runExceptT
      $ runTaskWithStatusReport console.reporter "Recompiling on file change..." "Recompilation on file change succeeded."
      $ recompileAndNotifyServer compileStartTime changedProjectFiles
  where
    recompileAndNotifyServer compileStartTime changedProjectFiles = do
      compileResult <- liftIO $ compileIO console waspProjectDir outDir
      let (compileWarnings, errors) = compileResultWarningsAndErrors compileResult
          notifyRecompileOutcome warnings watcherStatus devStatusEvent compileOutcome = liftIO $ do
            setWatcherStatus projectLock watcherStatus
            devStatusReporter.recordEvent devStatusEvent
            updateOngoingCompilationResultMVar ongoingCompilationResultMVar (warnings, errors)
            ServerGenerator.Start.notifyServer serverInbox $ ServerGenerator.Start.Compiled compileOutcome
      case compileResult.compileOutcome of
        Right appSpec -> do
          dbWarnings <- liftIO $ warnIfDbNeedsMigration console.writeRawOutput appSpec outDir
          projectRunConfig <- liftIO $ makeProjectRunConfig appSpec
          liftIO $ devStatusReporter.recordEvent $ DevUrlsUpdated $ DevStatus.makeDevUrls projectRunConfig
          let warnings = compileWarnings ++ dbWarnings
              compileChanges =
                ServerGenerator.Start.CompileChanges
                  { compileStartTime,
                    changedProjectFiles,
                    changedGeneratedAppPaths = compileResult.compileChangedGeneratedAppPaths
                  }
          liftIO $ reportErrorsThenWarnings console.reporter (warnings, errors)
          notifyRecompileOutcome
            warnings
            UpToDate
            CompileSucceeded
            (ServerGenerator.Start.SuccessfulCompile projectRunConfig compileChanges)
        Left _ -> do
          liftIO $ reportErrorsThenWarnings console.reporter (compileWarnings, errors)
          liftIO $ console.reporter.send $ Msg.Failure "Recompilation on file change failed." $ show (length errors) ++ " errors found"
          notifyRecompileOutcome
            compileWarnings
            CompilationFailed
            CompileFailed
            ServerGenerator.Start.FailedCompile
          -- Ends the task without its success text.
          throwError ()

updateOngoingCompilationResultMVar :: MVar ([CompileWarning], [CompileError]) -> ([CompileWarning], [CompileError]) -> IO ()
updateOngoingCompilationResultMVar ongoingCompilationResultMVar (warnings, errors) =
  -- Here we first ensure that MVar is empty, by taking from it if there is anything in it,
  -- and then we put into it the new compilation result.
  -- This is not atomic so in theory somebody could interject and put their own value
  -- just before we put the new value, but there is nobody else putting stuff into it
  -- at this moment so it will always be ok. We still use `tryPut` to avoid blocking in such
  -- case, even if only theoretical.
  tryTakeMVar ongoingCompilationResultMVar
    >> tryPutMVar ongoingCompilationResultMVar (warnings, errors)
    >> return ()

-- | The web app and server have their own logic for reading environment
-- variables autonomously, so we don't need to merge the different sources of
-- environment variables ourselves
-- (https://github.com/wasp-lang/wasp/issues/4739). However, we should still
-- check that they do not conflict with the environment variables that Wasp
-- itself uses to tell these apps where to run.
assertImplicitEnvVarsDontOverrideWaspEnvVars :: Path' Abs (Dir WaspProjectDir) -> ProjectRunConfig -> Command ()
assertImplicitEnvVarsDontOverrideWaspEnvVars waspProjectDir projectRunConfig = do
  implicitClientEnvVars <- liftIO $ readImplicitEnvVars Env.dotEnvClient
  implicitServerEnvVars <- liftIO $ readImplicitEnvVars Env.dotEnvServer
  waspClientEnvVars <- liftIO $ WebAppGenerator.makeEnvVars projectRunConfig

  -- We only use this to check for env vars being overridden. We throw away the
  -- merged env vars, because the generated apps will read the .env files and
  -- inherited environment themselves.
  _ <- implicitClientEnvVars `addEnvVarsUniqueC` waspClientEnvVars
  _ <- implicitServerEnvVars `addEnvVarsUniqueC` waspServerEnvVars

  return ()
  where
    waspServerEnvVars = ServerGenerator.makeEnvVars projectRunConfig

    readImplicitEnvVars dotEnvFile =
      mconcat
        [ readProjectFileIfExists dotEnvFile,
          EnvVarWithCtx.readEnvironment
        ]

    readProjectFileIfExists dotEnvFile =
      findFileInWaspProjectDir waspProjectDir dotEnvFile
        >>= maybe (return []) (EnvVarWithCtx.readDotEnvFile (SP.fromRelFile dotEnvFile))
