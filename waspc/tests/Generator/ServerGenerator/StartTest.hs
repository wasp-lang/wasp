{-# LANGUAGE TupleSections #-}

module Generator.ServerGenerator.StartTest where

import Control.Concurrent.Async (Async, cancel, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Void (Void)
import qualified StrongPath as SP
import System.Directory (createDirectoryIfMissing, doesFileExist, exeExtension, removeDirectoryRecursive, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((<.>), (</>))
import System.IO (readFile')
import System.Info (os)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldReturn, shouldStartWith)
import Test.Job.Util (writeOutput)
import Test.Process.Util (ProcessId, isPortAvailable, isProcessAlive, killProcess, makeTempPath, readProcessId, trim, waitShortlyUntil, waitUntil, writeExecutableFile)
import qualified Wasp.Generator.ServerGenerator.Common as ServerGenerator.Common
import Wasp.Generator.ServerGenerator.ServerEffect (ServerEffect (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Generator.ServerGenerator.Start
  ( CompileChanges (..),
    CompileOutcome (..),
    ServerEvent (..),
    ServerInbox,
    newServerInbox,
    notifyServer,
    startServer,
    waitUntilCompilesHandled,
  )
import qualified Wasp.Job as Job
import Wasp.Project.Common (WaspProjectDir, generatedAppDirInWaspProjectDir)
import Wasp.Project.RunConfig (ProjectRunConfig (..), makeLocalUrl)
import Wasp.Util (secondsToMicroSeconds)

spec_startServer :: Spec
spec_startServer =
  -- The fake `tsc` and `rollup` that bundle the server are shell scripts, which
  -- Windows can't run.
  unless (os == "mingw32") $ describe "development server" $ do
    it "starts, restarts, and stops the server across compile outcomes" $
      withServerFixture loopingServerScript $ \fixture -> do
        initialPid <- waitForServerStart fixture
        serverPort <- readServerPort fixture
        readBundleCount fixture `shouldReturn` 1
        readServerRuntimeEnv fixture
          `shouldReturn` "0\nhttp://localhost:0\nhttp://localhost:3000"
        isPortAvailable serverPort `shouldReturn` False
        void $ takeFirstStartTime fixture

        -- Client-only change: no bundle, no restart.
        notifySuccessfulCompile fixture NoChange
        waitUntilCompilesHandledOrFail fixture
        readBundleCount fixture `shouldReturn` 1
        readServerPid fixture `shouldReturn` initialPid
        isProcessAlive initialPid `shouldReturn` True
        clientOnlyCompileTime <- readLatestCompileStartTime fixture
        takeServerStatuses fixture `shouldReturn` [ServerRunning clientOnlyCompileTime]

        -- Runtime-only change: restart without bundling.
        restartOnlyPid <- compileAndWaitForServer fixture RestartServer
        restartOnlyPid `shouldNotBe` initialPid
        waitForServerExit initialPid
        readBundleCount fixture `shouldReturn` 1
        restartOnlyCompileTime <- readLatestCompileStartTime fixture
        takeServerStatuses fixture `shouldReturn` [ServerUpdating $ Just clientOnlyCompileTime, ServerRunning restartOnlyCompileTime]

        -- Server source change: bundle + restart.
        restartedPid <- compileAndWaitForServer fixture RebundleAndRestartServer
        restartedPid `shouldNotBe` restartOnlyPid
        waitForServerExit restartOnlyPid
        readBundleCount fixture `shouldReturn` 2
        restartedCompileTime <- readLatestCompileStartTime fixture
        takeServerStatuses fixture `shouldReturn` [ServerUpdating $ Just restartOnlyCompileTime, ServerRunning restartedCompileTime]

        -- Failed compile stops the server and releases its port.
        notifyFailedCompile fixture
        waitForServerExit restartedPid
        waitForPortRelease serverPort
        takeServerStatuses fixture `shouldReturn` [ServerDown CompileFailed]

        -- Next successful compile brings the server back even without
        -- server-related changes.
        recoveredPid <- compileAndWaitForServer fixture NoChange
        readBundleCount fixture `shouldReturn` 3
        recoveredCompileTime <- readLatestCompileStartTime fixture
        takeServerStatuses fixture `shouldReturn` [ServerUpdating Nothing, ServerRunning recoveredCompileTime]

        -- Restart-only also rebundles when there is no known-good server.
        notifyFailedCompile fixture
        waitForServerExit recoveredPid
        void $ compileAndWaitForServer fixture RestartServer
        readBundleCount fixture `shouldReturn` 4

    it "keeps the server running when a compile only changed spec files" $
      withServerFixture loopingServerScript $ \fixture -> do
        initialPid <- waitForServerStart fixture

        notifySuccessfulCompileWithChangedProjectFiles fixture [[SP.relfile|main.wasp.ts|], [SP.relfile|src/feature/feature.wasp.ts|]]
        waitUntilCompilesHandledOrFail fixture
        readBundleCount fixture `shouldReturn` 1
        readServerPid fixture `shouldReturn` initialPid
        isProcessAlive initialPid `shouldReturn` True

        -- Other user files can be imported by the server, so they are bundled.
        clearServerPid fixture
        notifySuccessfulCompileWithChangedProjectFiles fixture [[SP.relfile|src/feature/feature.ts|]]
        restartedPid <- waitForServerStart fixture
        restartedPid `shouldNotBe` initialPid
        readBundleCount fixture `shouldReturn` 2

    it "stops the server after a failed bundle and recovers on the next successful compile" $
      withServerFixture loopingServerScript $ \fixture -> do
        initialPid <- waitForServerStart fixture
        serverPort <- readServerPort fixture
        initialCompileTime <- takeFirstStartTime fixture

        writeFile (bundleScriptPath fixture) "process.exit(1);\n"
        notifySuccessfulCompile fixture RebundleAndRestartServer
        waitForServerExit initialPid
        waitForPortRelease serverPort
        takeServerStatuses fixture `shouldReturn` [ServerUpdating $ Just initialCompileTime, ServerDown BundleFailed]

        writeFile (bundleScriptPath fixture) bundleScript
        recoveredPid <- compileAndWaitForServer fixture NoChange
        recoveredPid `shouldNotBe` initialPid
        readBundleCount fixture `shouldReturn` 2

    it "interrupts bundling when files change, and bundles again on the next compile" $
      withServerFixture loopingServerScript $ \fixture -> do
        initialPid <- waitForServerStart fixture
        initialCompileTime <- takeFirstStartTime fixture

        -- The bundle only finishes in time if it's interrupted, so the
        -- controller can't handle the next compile until it is.
        appendFile (bundleScriptPath fixture) "setTimeout(() => {}, 60000);\n"
        notifySuccessfulCompile fixture RebundleAndRestartServer
        waitShortlyUntil "the bundle starts" $ (== 2) <$> readBundleCount fixture
        notifyServer (_inbox fixture) . FilesChanged =<< getCurrentTime
        waitUntilCompilesHandledOrFail fixture
        readServerPid fixture `shouldReturn` initialPid
        isProcessAlive initialPid `shouldReturn` True
        takeServerStatuses fixture `shouldReturn` [ServerUpdating $ Just initialCompileTime]

        -- The server is out of date, so even a compile without server
        -- changes bundles it again.
        writeFile (bundleScriptPath fixture) bundleScript
        newPid <- compileAndWaitForServer fixture NoChange
        newPid `shouldNotBe` initialPid
        readBundleCount fixture `shouldReturn` 3
        newCompileTime <- readLatestCompileStartTime fixture
        takeServerStatuses fixture `shouldReturn` [ServerUpdating $ Just initialCompileTime, ServerRunning newCompileTime]

    it "handles the compiles queued while bundling together, rebundling if any of them failed" $
      withServerFixture loopingServerScript $ \fixture -> do
        void $ waitForServerStart fixture
        initialCompileTime <- takeFirstStartTime fixture

        -- The bundle runs until we release it, so the compiles below queue up.
        appendFile (bundleScriptPath fixture) $
          unlines
            [ "const fs = require('node:fs');",
              "const waitForRelease = setInterval(() => fs.existsSync('release') && clearInterval(waitForRelease), 50);"
            ]
        notifySuccessfulCompile fixture RebundleAndRestartServer
        bundledCompileTime <- readLatestCompileStartTime fixture
        waitShortlyUntil "the bundle starts" $ (== 2) <$> readBundleCount fixture
        notifyFailedCompile fixture
        notifySuccessfulCompile fixture NoChange
        latestCompileTime <- readLatestCompileStartTime fixture
        writeFile (serverDirPath fixture </> "release") ""

        -- The server from the previous bundle runs while the server is bundled
        -- again, so we wait for the controller to replace it first.
        waitShortlyUntil "the server is bundled again" $ (== 3) <$> readBundleCount fixture
        waitUntilCompilesHandledOrFail fixture
        serverPid <- waitForServerStart fixture
        isProcessAlive serverPid `shouldReturn` True
        takeServerStatuses fixture
          `shouldReturn` [ ServerUpdating $ Just initialCompileTime,
                           ServerRunning bundledCompileTime,
                           ServerUpdating $ Just bundledCompileTime,
                           ServerRunning latestCompileTime
                         ]

    it "starts the server again after it crashes, on the next successful compile" $
      withServerFixture crashingServerScript $ \fixture -> do
        waitUntil "crashed server pid file" serverStartTimeoutSeconds $
          doesFileExist (serverPidFilePath fixture)
        crashedPid <- readServerPid fixture
        waitForServerExit crashedPid
        waitShortlyUntil "the server exit is reported" $ (== 3) . length <$> readIORef (_serverStatuses fixture)
        (_, statusesAfterStart) <- takeFirstStart fixture
        statusesAfterStart `shouldBe` [ServerDown $ ProcessExited $ ExitFailure 1]

        writeServerStartScript fixture loopingServerScript
        newPid <- compileAndWaitForServer fixture NoChange
        newPid `shouldNotBe` crashedPid
        readBundleCount fixture `shouldReturn` 2
        newCompileTime <- readLatestCompileStartTime fixture
        takeServerStatuses fixture `shouldReturn` [ServerUpdating Nothing, ServerRunning newCompileTime]

    it "keeps reporting a crashed server as down when a compile arrives while its job is still finishing" $ do
      serverJobCanFinish <- newEmptyMVar
      let holdServerJobAfterExitReport outputChunk =
            when ("Server process exited" `T.isInfixOf` outputChunk) $ readMVar serverJobCanFinish
      withServerFixtureObservingOutput holdServerJobAfterExitReport crashingServerScript $ \fixture -> do
        waitShortlyUntil "the server exit is reported" $ (== 3) . length <$> readIORef (_serverStatuses fixture)
        (_, statusesAfterStart) <- takeFirstStart fixture
        statusesAfterStart `shouldBe` [ServerDown $ ProcessExited $ ExitFailure 1]

        notifySuccessfulCompile fixture NoChange
        waitUntilCompilesHandledOrFail fixture
        readBundleCount fixture `shouldReturn` 1
        takeServerStatuses fixture `shouldReturn` [ServerDown $ ProcessExited $ ExitFailure 1]

        putMVar serverJobCanFinish ()

    it "restarts the server once the previous one releases its port, without another compile" $
      withServerFixture slowlyStoppingServerScript $ \fixture -> do
        initialPid <- waitForServerStart fixture
        serverPort <- readServerPort fixture

        -- The new server listens on the same port, so it only starts if the
        -- controller waits for the previous one to release it.
        restartedPid <- compileAndWaitForServer fixture RestartServer
        restartedPid `shouldNotBe` initialPid
        isProcessAlive initialPid `shouldReturn` False
        readServerPort fixture `shouldReturn` serverPort

    it "reports a server crash that happens while the server is being rebundled" $
      withServerFixture loopingServerScript $ \fixture -> do
        void $ waitForServerStart fixture
        initialCompileTime <- takeFirstStartTime fixture
        -- The bundle kills the server, and gives Wasp a moment to notice.
        appendFile (bundleScriptPath fixture) $
          unlines
            [ "process.kill(Number(require('node:fs').readFileSync(" <> show (serverPidFilePath fixture) <> ", 'utf8')), 'SIGKILL');",
              "setTimeout(() => {}, 500);"
            ]
        notifySuccessfulCompile fixture RebundleAndRestartServer
        waitShortlyUntil "server crash report" $ ("Server process exited" `T.isInfixOf`) <$> readIORef (_output fixture)
        -- The new server can already be running.
        takeServerStatuses fixture >>= (`shouldStartWith` [ServerUpdating $ Just initialCompileTime, ServerUpdating Nothing])

    it "restarts the server with the run config of the latest compile" $
      withServerFixture loopingServerScript $ \fixture -> do
        void $ waitForServerStart fixture
        let managedDatabaseUrl = "file:./dev.db"

        -- E.g. the user removed their DATABASE_URL from .env.server, so Wasp
        -- passes the managed database's URL.
        void $ compileWithRunConfigAndWaitForServer fixture projectRunConfig {databaseUrl = Just managedDatabaseUrl} RestartServer
        readServerDatabaseUrl fixture `shouldReturn` managedDatabaseUrl

        -- E.g. the user added their DATABASE_URL to .env.server, so Wasp stops
        -- passing the managed database's URL.
        void $ compileWithRunConfigAndWaitForServer fixture projectRunConfig {databaseUrl = Nothing} RestartServer
        readServerDatabaseUrl fixture >>= (`shouldNotBe` managedDatabaseUrl)

    it "restarts the server without bundling when only the run config changed" $
      withServerFixture loopingServerScript $ \fixture -> do
        initialPid <- waitForServerStart fixture
        let changedProjectRunConfig = projectRunConfig {clientUrl = makeLocalUrl 3000 (Just [SP.absdirP|/app/|])}

        -- E.g. the user changed `client.baseDir`, which only changes client
        -- files, but the server needs the new client URL.
        restartedPid <- compileWithRunConfigAndWaitForServer fixture changedProjectRunConfig NoChange
        restartedPid `shouldNotBe` initialPid
        readServerRuntimeEnv fixture `shouldReturn` "0\nhttp://localhost:0\nhttp://localhost:3000/app/"
        readBundleCount fixture `shouldReturn` 1

        -- The server already runs with this run config.
        notifySuccessfulCompileWithRunConfig fixture changedProjectRunConfig NoChange
        waitUntilCompilesHandledOrFail fixture
        readServerPid fixture `shouldReturn` restartedPid
        isProcessAlive restartedPid `shouldReturn` True

projectRunConfig :: ProjectRunConfig
projectRunConfig =
  ProjectRunConfig
    { clientUrl = makeLocalUrl 3000 Nothing,
      serverUrl = makeLocalUrl 0 Nothing,
      clientPort = 3000,
      serverPort = 0,
      databaseUrl = Nothing
    }

data ServerFixture = ServerFixture
  { _waspProjectDirPath :: FilePath,
    _inbox :: ServerInbox,
    _output :: IORef Text,
    _serverStatuses :: IORef [ServerStatus],
    _latestCompileStartTime :: IORef (Maybe UTCTime)
  }

-- | Runs a controller against a fake Wasp project for the duration of a test.
-- Checks that cancellation stops the server and releases its port afterwards.
--
-- The server runs from the Wasp project dir, so the server scripts read and
-- write their files there.
withServerFixture :: String -> (ServerFixture -> IO ()) -> IO ()
withServerFixture = withServerFixtureObservingOutput (const $ return ())

-- | Like 'withServerFixture', but also calls @onOutputChunk@ with every output
-- chunk, on the thread that emitted it.
withServerFixtureObservingOutput :: (Text -> IO ()) -> String -> (ServerFixture -> IO ()) -> IO ()
withServerFixtureObservingOutput onOutputChunk serverScript test = do
  waspProjectDirPath <- makeTempPath "wasp-server-controller-test"
  inbox <- newServerInbox
  output <- newIORef ""
  serverStatuses <- newIORef []
  latestCompileStartTime <- newIORef Nothing
  let fixture = ServerFixture waspProjectDirPath inbox output serverStatuses latestCompileStartTime
  createDirectoryIfMissing True $ serverBundleDirPath fixture
  createNodeBin fixture "tsc" "exit 0"
  createNodeBin fixture "rollup" "exec node bundle.js"
  writeFile (bundleScriptPath fixture) bundleScript
  writeFile (serverDirPath fixture </> "loadDotEnv.cjs") ""
  writeFile (serverPortFilePath fixture) "0"
  writeServerStartScript fixture serverScript
  generatedAppDir <- SP.parseAbsDir $ generatedAppDirPath fixture
  let runController =
        Job.run writeOutput
          $ Job.captureOutput
          $ Job.observeOutput (\_ chunk -> modifyIORef' output (<> chunk) >> onOutputChunk chunk)
          $ startServer reportServerStatus projectRunConfig generatedAppDir inbox
      reportServerStatus serverStatus =
        atomicModifyIORef' serverStatuses $ \statuses -> (statuses ++ [serverStatus], ())
  withAsync
    runController
    (\controllerJob -> test fixture >> stopController fixture controllerJob)
    `finally` cleanUpFixture fixture

bundleScript :: String
bundleScript = "require('node:fs').appendFileSync('bundles.log', 'bundled\\n');\n"

-- | Creates an executable in the server's node_modules/.bin that runs the given
-- shell command, like npm does when installing a package with a bin.
createNodeBin :: ServerFixture -> String -> Text -> IO ()
createNodeBin fixture binName command = do
  let binDir = serverDirPath fixture </> "node_modules" </> ".bin"
      binPath = binDir </> binName <.> exeExtension
  createDirectoryIfMissing True binDir
  writeExecutableFile binPath $ "#!/bin/sh\n" <> command <> "\n"

cleanUpFixture :: ServerFixture -> IO ()
cleanUpFixture fixture = do
  killPidFromFile $ serverPidFilePath fixture
  void (try (removeDirectoryRecursive $ _waspProjectDirPath fixture) :: IO (Either SomeException ()))
  where
    killPidFromFile pidFilePath = do
      exists <- doesFileExist pidFilePath
      when exists $ readProcessId pidFilePath >>= killProcess

loopingServerScript :: String
loopingServerScript =
  unlines
    [ "const fs = require('node:fs');",
      "const net = require('node:net');",
      "fs.writeFileSync('runtime-env.txt', [process.env.PORT, process.env.WASP_SERVER_URL, process.env.WASP_WEB_CLIENT_URL].join('\\n'));",
      "fs.writeFileSync('" <> serverDatabaseUrlFileName <> "', process.env.DATABASE_URL ?? '');",
      "const port = Number(fs.readFileSync('" <> serverPortFileName <> "', 'utf8'));",
      "const server = net.createServer();",
      "server.listen(port, '127.0.0.1', () => {",
      "  fs.writeFileSync('" <> serverPortFileName <> "', String(server.address().port));",
      "  fs.writeFileSync('server.pid.tmp', String(process.pid));",
      "  fs.renameSync('server.pid.tmp', 'server.pid');",
      "});",
      "const stop = () => server.close(() => process.exit(0));",
      "process.on('SIGINT', stop);",
      "process.on('SIGTERM', stop);"
    ]

-- | Like 'loopingServerScript', but takes a while to release its port when
-- it's stopped.
slowlyStoppingServerScript :: String
slowlyStoppingServerScript =
  loopingServerScript
    <> unlines
      [ "process.removeAllListeners('SIGTERM');",
        "process.on('SIGTERM', () => setTimeout(stop, 1500));"
      ]

crashingServerScript :: String
crashingServerScript =
  unlines
    [ "const fs = require('node:fs');",
      "fs.writeFileSync('server.pid.tmp', String(process.pid));",
      "fs.renameSync('server.pid.tmp', 'server.pid');",
      "process.exit(1);"
    ]

writeServerStartScript :: ServerFixture -> String -> IO ()
writeServerStartScript fixture = writeFile (serverBundleDirPath fixture </> "server.js")

generatedAppDirPath :: ServerFixture -> FilePath
generatedAppDirPath fixture =
  _waspProjectDirPath fixture </> SP.fromRelDir generatedAppDirInWaspProjectDir

serverDirPath :: ServerFixture -> FilePath
serverDirPath fixture =
  generatedAppDirPath fixture </> SP.fromRelDir ServerGenerator.Common.serverRootDirInGeneratedAppDir

serverBundleDirPath :: ServerFixture -> FilePath
serverBundleDirPath fixture = serverDirPath fixture </> "bundle"

serverPidFilePath :: ServerFixture -> FilePath
serverPidFilePath fixture = _waspProjectDirPath fixture </> "server.pid"

bundlesLogFilePath :: ServerFixture -> FilePath
bundlesLogFilePath fixture = serverDirPath fixture </> "bundles.log"

bundleScriptPath :: ServerFixture -> FilePath
bundleScriptPath fixture = serverDirPath fixture </> "bundle.js"

serverPortFileName :: FilePath
serverPortFileName = "server-port.txt"

serverDatabaseUrlFileName :: FilePath
serverDatabaseUrlFileName = "server-database-url.txt"

-- | The port, server URL, and client URL the server started with.
readServerRuntimeEnv :: ServerFixture -> IO String
readServerRuntimeEnv fixture = readFile' (_waspProjectDirPath fixture </> "runtime-env.txt")

readServerDatabaseUrl :: ServerFixture -> IO String
readServerDatabaseUrl fixture = readFile' (_waspProjectDirPath fixture </> serverDatabaseUrlFileName)

serverPortFilePath :: ServerFixture -> FilePath
serverPortFilePath fixture = _waspProjectDirPath fixture </> serverPortFileName

-- | How long we give the server to start. It is generous because starting it
-- includes bundling it and launching Node, which can be slow on a busy CI
-- machine.
serverStartTimeoutSeconds :: Double
serverStartTimeoutSeconds = 30

waitForServerStart :: ServerFixture -> IO ProcessId
waitForServerStart fixture = do
  waitUntil "server start" serverStartTimeoutSeconds $ do
    pidFileExists <- doesFileExist $ serverPidFilePath fixture
    if pidFileExists
      then do
        serverPid <- readServerPid fixture
        serverPort <- readServerPort fixture
        processAlive <- isProcessAlive serverPid
        -- Checking the port binds it, so we don't do it for a PID file left
        -- by a previous server: the next one might be binding the port.
        if processAlive
          then not <$> isPortAvailable serverPort
          else return False
      else return False
  readServerPid fixture

compileAndWaitForServer :: ServerFixture -> ServerEffect -> IO ProcessId
compileAndWaitForServer fixture = compileWithRunConfigAndWaitForServer fixture projectRunConfig

-- | Clears the previous PID so waiting cannot mistake the old server for the new one.
compileWithRunConfigAndWaitForServer :: ServerFixture -> ProjectRunConfig -> ServerEffect -> IO ProcessId
compileWithRunConfigAndWaitForServer fixture compiledProjectRunConfig serverEffect = do
  clearServerPid fixture
  notifySuccessfulCompileWithRunConfig fixture compiledProjectRunConfig serverEffect
  waitForServerStart fixture

waitForServerExit :: ProcessId -> IO ()
waitForServerExit pid = waitShortlyUntil "the server exits" $ not <$> isProcessAlive pid

waitForPortRelease :: String -> IO ()
waitForPortRelease port = waitShortlyUntil "the server port is released" $ isPortAvailable port

-- | Checks graceful shutdown before removing the PID used for fallback cleanup.
stopController :: ServerFixture -> Async (Void, Text) -> IO ()
stopController fixture controllerJob = do
  serverPid <- readServerPid fixture
  serverPort <- readServerPort fixture
  cancel controllerJob
  waitForServerExit serverPid
  waitForPortRelease serverPort
  clearServerPid fixture

readServerPid :: ServerFixture -> IO ProcessId
readServerPid fixture = readProcessId (serverPidFilePath fixture)

readServerPort :: ServerFixture -> IO String
readServerPort fixture = trim <$> readFile' (serverPortFilePath fixture)

clearServerPid :: ServerFixture -> IO ()
clearServerPid fixture = removeFileIfExists $ serverPidFilePath fixture

removeFileIfExists :: FilePath -> IO ()
removeFileIfExists filePath = do
  exists <- doesFileExist filePath
  when exists $ removeFile filePath

readBundleCount :: ServerFixture -> IO Int
readBundleCount fixture = do
  exists <- doesFileExist $ bundlesLogFilePath fixture
  if exists
    then length . lines <$> readFile' (bundlesLogFilePath fixture)
    else return 0

notifySuccessfulCompile :: ServerFixture -> ServerEffect -> IO ()
notifySuccessfulCompile fixture = notifySuccessfulCompileWithRunConfig fixture projectRunConfig

notifySuccessfulCompileWithRunConfig :: ServerFixture -> ProjectRunConfig -> ServerEffect -> IO ()
notifySuccessfulCompileWithRunConfig fixture compiledProjectRunConfig serverEffect = do
  compileStartTime <- getCurrentTime
  writeIORef (_latestCompileStartTime fixture) $ Just compileStartTime
  notifyServer (_inbox fixture) $ Compiled $ SuccessfulCompile compiledProjectRunConfig $ compileChangesWithEffect compileStartTime serverEffect

notifySuccessfulCompileWithChangedProjectFiles :: ServerFixture -> [SP.Path' (SP.Rel WaspProjectDir) SP.File'] -> IO ()
notifySuccessfulCompileWithChangedProjectFiles fixture changedProjectFiles = do
  compileStartTime <- getCurrentTime
  notifyServer (_inbox fixture)
    $ Compiled
    $ SuccessfulCompile projectRunConfig
    $ (compileChangesWithEffect compileStartTime NoChange) {_changedProjectFiles = changedProjectFiles}

-- | The changes of a compile that started at the given time, that have the
-- given effect on the server.
compileChangesWithEffect :: UTCTime -> ServerEffect -> CompileChanges
compileChangesWithEffect compileStartTime serverEffect =
  CompileChanges
    { _compileStartTime = compileStartTime,
      _changedProjectFiles = [],
      _changedGeneratedAppPaths = case serverEffect of
        NoChange -> []
        RestartServer -> [Left [SP.relfile|server/.env|]]
        RebundleAndRestartServer -> [Left [SP.relfile|server/src/server.ts|]]
    }

notifyFailedCompile :: ServerFixture -> IO ()
notifyFailedCompile fixture = notifyServer (_inbox fixture) $ Compiled FailedCompile

readLatestCompileStartTime :: ServerFixture -> IO UTCTime
readLatestCompileStartTime fixture =
  readIORef (_latestCompileStartTime fixture) >>= maybe (fail "No compile was notified") return

-- | Takes the statuses of the server's first start, which is built for the
-- controller's own start time, and returns that time and the statuses after
-- it.
takeFirstStart :: ServerFixture -> IO (UTCTime, [ServerStatus])
takeFirstStart fixture =
  takeServerStatuses fixture >>= \case
    ServerUpdating Nothing : ServerRunning startTime : statusesAfterStart -> return (startTime, statusesAfterStart)
    statuses -> fail $ "Expected the statuses of the server's first start, but got: " ++ show statuses

takeFirstStartTime :: ServerFixture -> IO UTCTime
takeFirstStartTime fixture = do
  (startTime, statusesAfterStart) <- takeFirstStart fixture
  statusesAfterStart `shouldBe` []
  return startTime

-- | The statuses the controller reported since the last call.
takeServerStatuses :: ServerFixture -> IO [ServerStatus]
takeServerStatuses fixture = atomicModifyIORef' (_serverStatuses fixture) ([],)

-- | Waits until the controller has handled the compiles it was notified
-- about, failing instead of hanging if it doesn't.
waitUntilCompilesHandledOrFail :: ServerFixture -> IO ()
waitUntilCompilesHandledOrFail fixture =
  timeout (secondsToMicroSeconds 60) (waitUntilCompilesHandled $ _inbox fixture)
    >>= maybe (expectationFailure "The controller didn't handle the compiles in time") return
