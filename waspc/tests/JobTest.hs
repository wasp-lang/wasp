module JobTest where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async qualified as Async
import Control.Exception (IOException, finally, throwIO, try)
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromJust)
import Data.Text qualified as T
import StrongPath qualified as SP
import System.Directory (doesFileExist, removeFile)
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Info qualified
import System.Timeout (timeout)
import Test.Hspec (Spec, anyIOException, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy, shouldThrow)
import Test.Job.Util (writeOutput)
import Test.Process.Util (ProcessId, isProcessAlive, killProcess, makeTempPath, readProcessId, waitShortlyUntil)
import Wasp.Job qualified as Job
import Wasp.Util (secondsToMicroSeconds)
import Wasp.Util.IO.Process (OutputStream (..))

spec_Job :: Spec
spec_Job = do
  describe "run" $ do
    it "writes each output to the stream it was emitted on, prefixed if its job has a type" $ do
      writtenOutputs <- newIORef []
      let recordOutput outputStream output = modifyIORef' writtenOutputs ((outputStream, output) :)
      Job.run recordOutput $ do
        Job.emitOutput Stdout "plain\n"
        Job.prefixWith Job.Server $ Job.emitOutput Stderr "prefixed\n"
      outputs <- reverse <$> readIORef writtenOutputs
      map fst outputs `shouldBe` [Stdout, Stderr]
      take 1 (map snd outputs) `shouldBe` ["plain\n"]
      last (map snd outputs) `shouldSatisfy` \output -> "Server" `T.isInfixOf` output && "prefixed\n" `T.isSuffixOf` output

  describe "captureOutput" $ do
    it "collects stdout and stderr in the order they were emitted" $ do
      let job = do
            Job.emitOutput Stdout "first "
            Job.emitOutput Stderr "second "
            Job.emitOutput Stdout "last"
      Job.run writeOutput (Job.captureOutput job) `shouldReturn` ((), "first second last")

    it "doesn't pass the output on" $ do
      outputCount <- newIORef (0 :: Int)
      let job =
            Job.observeOutput (\_ _ -> modifyIORef' outputCount (+ 1))
              $ Job.captureOutput
              $ Job.emitOutput Stdout "captured"
      _ <- Job.run writeOutput job
      readIORef outputCount `shouldReturn` 0

  describe "observeOutput" $ do
    it "calls the action with every output, and passes it on" $ do
      tappedOutputs <- newIORef []
      let job =
            Job.captureOutput $
              Job.observeOutput (\outputStream output -> modifyIORef' tappedOutputs ((outputStream, output) :)) $ do
                Job.emitOutput Stdout "first"
                Job.emitOutput Stderr "second"
      Job.run writeOutput job `shouldReturn` ((), "firstsecond")
      reverse <$> readIORef tappedOutputs `shouldReturn` [(Stdout, "first"), (Stderr, "second")]

  describe "race" $ do
    it "returns the result of the job that finishes first" $ do
      let slowJob = liftIO $ threadDelay $ secondsToMicroSeconds 10
      timeout (secondsToMicroSeconds 5) (Job.run writeOutput $ Job.race slowJob (return ("fast" :: String)))
        `shouldReturn` Just (Right "fast")

    -- On Windows, stopping a job waits for its process to exit by itself,
    -- because reading the process's output can't be interrupted there.
    unless (System.Info.os == "mingw32") $
      it "stops the process of the job that didn't finish" $ do
        pidPath <- makeTempPath "wasp-race-process"
        -- The process exits by itself after a while, so that the test fails
        -- instead of hanging if stopping it doesn't work.
        let slowProcess = nodeWithArgs (writePidFileScript <> "setTimeout(() => {}, 10000);") [pidPath]
            jobThatFinishesOnceProcessStarts = liftIO $ waitShortlyUntil "the process starts" $ doesFileExist pidPath
        ( do
            result <-
              timeout (secondsToMicroSeconds 5)
                $ Job.run writeOutput
                $ Job.race (Job.fromProc slowProcess) jobThatFinishesOnceProcessStarts
            case result of
              Just (Right ()) -> do
                pid <- readProcessId pidPath
                waitShortlyUntil "the process exits" $ not <$> isProcessAlive pid
              _ -> expectationFailure $ "Expected the race to finish, but got: " <> show result
          )
          `finally` removePidFile pidPath

  describe "andThen" $ do
    it "runs the second job if the first one succeeds" $ do
      let job =
            (Job.emitOutput Stdout "first " >> return ExitSuccess)
              `Job.andThen` (Job.emitOutput Stdout "second" >> return (ExitFailure 2))
      Job.run writeOutput (Job.captureOutput job) `shouldReturn` (ExitFailure 2, "first second")

    it "doesn't run the second job if the first one fails" $ do
      let job =
            (Job.emitOutput Stdout "first" >> return (ExitFailure 1))
              `Job.andThen` (Job.emitOutput Stdout " second" >> return ExitSuccess)
      Job.run writeOutput (Job.captureOutput job) `shouldReturn` (ExitFailure 1, "first")

  describe "fromProc" $ do
    it "returns the exit code of the process" $ do
      runProcessJob (Job.fromProc $ node "process.exit(7)") `shouldReturn` Just (ExitFailure 7)

    it "emits the process's stdout and stderr" $ do
      let process = node "process.stdout.write('out'); setTimeout(() => process.stderr.write('err'), 100);"
      runProcessJob (Job.captureOutput $ Job.fromProc process)
        `shouldReturn` Just (ExitSuccess, "outerr")

    it "emits all the output before returning the exit code" $ do
      let process = node "process.stdout.write('x'.repeat(200000)); process.exitCode = 7;"
      runProcessJob (Job.captureOutput $ Job.fromProc process)
        `shouldReturn` Just (ExitFailure 7, T.replicate 200000 "x")

    it "decodes UTF-8 output split across chunks, replacing incomplete characters" $ do
      let euroSignCount = 40000 :: Int
          process =
            node $
              "process.stdout.write(Buffer.concat([Buffer.from('\8364'.repeat("
                <> show euroSignCount
                <> ")), Buffer.from([0xe2])]));"
      runProcessJob (Job.captureOutput $ Job.fromProc process)
        `shouldReturn` Just (ExitSuccess, T.replicate euroSignCount "\8364" <> "\65533")

    -- The test checks whether the process exited with `isProcessAlive`, which
    -- doesn't work on Windows.
    unless (System.Info.os == "mingw32") $
      it "emits all the output of a process that exited, even if the job is stopped right after" $ do
        pidPath <- makeTempPath "wasp-exited-process"
        let process = nodeWithArgs (writePidFileScript <> "process.stdout.write('x'.repeat(200000));") [pidPath]
            -- Passing the output on slowly leaves some of it unread when the
            -- process exits.
            passOutputOnSlowly = Job.observeOutput (\_ _ -> threadDelay 50000)
            waitForProcessExit = do
              waitShortlyUntil "the process starts" $ doesFileExist pidPath
              pid <- readProcessId pidPath
              let pollUntilExited = isProcessAlive pid >>= \alive -> when alive $ threadDelay 10000 >> pollUntilExited
              pollUntilExited
        ( do
            result <-
              timeout (secondsToMicroSeconds 10)
                $ Job.run writeOutput
                $ Job.captureOutput
                $ Job.race (passOutputOnSlowly $ Job.fromProc process) (liftIO waitForProcessExit)
            T.length . snd <$> result `shouldBe` Just 200000
          )
          `finally` removePidFile pidPath

    it "gives the process Wasp's env vars, overridden by the ones set on it" $ do
      let inheritedVar = "WASP_JOB_TEST_INHERITED"
          overriddenVar = "WASP_JOB_TEST_OVERRIDDEN"
          process =
            Job.addEnvVarsOverride [(overriddenVar, "set")]
              $ node
              $ "process.stdout.write(process.env." <> inheritedVar <> " + ' ' + process.env." <> overriddenVar <> ")"
      ( do
          setEnv inheritedVar "inherited"
          setEnv overriddenVar "inherited"
          runProcessJob (Job.captureOutput $ Job.fromProc process)
            `shouldReturn` Just (ExitSuccess, "inherited set")
        )
        `finally` mapM_ unsetEnv [inheritedVar, overriddenVar]

    it "gives an empty stdin to a process that isn't interactive" $ do
      let readsStdinToEnd = node "process.stdin.resume(); process.stdin.on('end', () => process.exit(3));"
      runProcessJob (Job.fromProc readsStdinToEnd)
        `shouldReturn` Just (ExitFailure 3)

    -- On Windows, stopping a job waits for its process to exit by itself,
    -- because reading the process's output can't be interrupted there.
    unless (System.Info.os == "mingw32") $
      it "stops the process and fails if emitting its output fails" $ do
        pidPath <- makeTempPath "wasp-failing-output-process"
        -- The process exits by itself after a while, so that the test fails
        -- instead of hanging if stopping it doesn't work.
        let process = nodeWithArgs (writePidFileScript <> "process.stdout.write('out'); setTimeout(() => {}, 10000);") [pidPath]
            failOnOutput = Job.observeOutput $ \_ _ -> throwIO $ userError "Emitting output failed"
        ( do
            result <- timeout (secondsToMicroSeconds 5) $ tryIOException $ Job.run writeOutput $ failOnOutput $ Job.fromProc process
            case result of
              Just (Left _) -> do
                pid <- readProcessId pidPath
                waitShortlyUntil "the process exits" $ not <$> isProcessAlive pid
              _ -> expectationFailure $ "Expected the job to fail, but got: " <> show result
          )
          `finally` removePidFile pidPath

    -- On Windows, stopping a job waits for its process to exit by itself,
    -- because reading the process's output can't be interrupted there.
    unless (System.Info.os == "mingw32") $
      it "doesn't stop another job's process when one job is stopped" $
        withRunningProcess "" $ \first firstPid ->
          withRunningProcess "" $ \second secondPid -> do
            Async.cancel first
            waitShortlyUntil "the first process exits" $ not <$> isProcessAlive firstPid
            Async.poll second >>= \case
              Nothing -> isProcessAlive secondPid `shouldReturn` True
              Just _ -> expectationFailure "Stopping one job stopped another job's process"

    -- On Windows, stopping a job waits for its process to exit by itself,
    -- because reading the process's output can't be interrupted there.
    unless (System.Info.os == "mingw32") $
      it "waits for the process to exit when the job is stopped" $
        withRunningProcess "process.on('SIGTERM', () => setTimeout(() => process.exit(0), 1500));" $ \running pid -> do
          Async.cancel running
          isProcessAlive pid `shouldReturn` False

    -- On Windows, stopping a job waits for its process to exit by itself,
    -- because reading the process's output can't be interrupted there.
    unless (System.Info.os == "mingw32") $
      it "stops waiting for the process to exit after a while when the job is stopped" $
        withRunningProcess "process.on('SIGTERM', () => {});" $ \running pid -> do
          timeout (secondsToMicroSeconds 10) (Async.cancel running) `shouldReturn` Just ()
          isProcessAlive pid `shouldReturn` True

  describe "proc" $
    it "fails if the executable isn't in any node_modules/.bin directory or the PATH" $
      withSystemTempDirectory "wasp-job-test" $ \tempDir -> do
        let dir = fromJust $ SP.parseAbsDir tempDir
        Job.run writeOutput (Job.fromProc $ Job.setCwd dir $ Job.proc "missing-tool" [])
          `shouldThrow` anyIOException

-- | Fails the test instead of hanging it if the process doesn't finish.
runProcessJob :: Job.Job a -> IO (Maybe a)
runProcessJob = timeout (secondsToMicroSeconds 10) . Job.run writeOutput

node :: String -> Job.CreateJobProcess
node script = nodeWithArgs script []

nodeWithArgs :: String -> [String] -> Job.CreateJobProcess
nodeWithArgs script args = Job.proc "node" $ ["-e", script] <> args

-- | Runs a process as a job while the action runs, once the process has
-- started. The process runs the given script, and then keeps running until
-- it's stopped.
withRunningProcess :: String -> (Async.Async ExitCode -> ProcessId -> IO ()) -> IO ()
withRunningProcess script action = do
  pidPath <- makeTempPath "wasp-running-process"
  let process =
        nodeWithArgs
          ( unlines
              [ script,
                writePidFileScript,
                "setInterval(() => {}, 1000);"
              ]
          )
          [pidPath]
  Async.withAsync
    (Job.run writeOutput $ Job.fromProc process)
    ( \running -> do
        waitShortlyUntil "the process starts" $ doesFileExist pidPath
        pid <- readProcessId pidPath
        action running pid `finally` killProcess pid
    )
    `finally` removePidFile pidPath

-- | Writes the process's ID to the file at the path given as its first
-- argument, all at once, so that it's never read half-written.
writePidFileScript :: String
writePidFileScript =
  unlines
    [ "const pidPath = process.argv[1];",
      "require('node:fs').writeFileSync(pidPath + '" <> pidTmpFileSuffix <> "', String(process.pid));",
      "require('node:fs').renameSync(pidPath + '" <> pidTmpFileSuffix <> "', pidPath);"
    ]

-- | Removes the file written by 'writePidFileScript', and the temporary one it
-- writes first, in case the process stopped before renaming it.
removePidFile :: FilePath -> IO ()
removePidFile pidPath = mapM_ removeIfExists [pidPath, pidPath <> pidTmpFileSuffix]

pidTmpFileSuffix :: String
pidTmpFileSuffix = ".tmp"

tryIOException :: IO a -> IO (Either IOException a)
tryIOException = try

removeIfExists :: FilePath -> IO ()
removeIfExists path = do
  exists <- doesFileExist path
  when exists $ removeFile path
