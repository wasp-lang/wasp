module Wasp.Generator.Start
  ( start,
  )
where

import Control.Concurrent (MVar, newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM (STM, atomically, check)
import Control.Monad (forever, void)
import Control.Monad.IO.Class (liftIO)
import Data.Void (Void, absurd)
import StrongPath (Abs, Dir, Path')
import System.Exit (ExitCode)
import Wasp.Generator.NodeCommand qualified as NodeCommand
import Wasp.Generator.ServerGenerator.RunConfig (makeEnvVars)
import Wasp.Generator.WebAppGenerator.NodeCommands qualified as WebAppNodeCommands
import Wasp.Job qualified as J
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.RunConfig (ProjectRunConfig)
import Wasp.Util (secondsToMicroSeconds)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)

-- | This is a blocking action, that will start the process that runs the app
--   (Vite's dev server, with the server inside it), and will run until it exits.
--   Vite reloads the changed code by itself. The app gets its URL, port and
--   database from @readRunConfig@, so the process restarts whenever that changes.
--   It also receives 'onJobsQuietDown' IO action, which it executes every time all the processes
--   go quiet (don't produce any stdout/err) for some time (5s), after they have previously
--   produced some output.
start :: WriteOutput -> Path' Abs (Dir WaspProjectDir) -> STM ProjectRunConfig -> IO () -> IO (Either String ())
start writeOutput waspProjectDir readRunConfig onJobsQuietDown = do
  exitCode <-
    J.run writeOutput $
      withJobsQuietDownListener onJobsQuietDown $
        J.prefixWith J.App runUntilExit

  return $ Left $ "The app failed with exit code " ++ show exitCode ++ "."
  where
    runUntilExit :: J.Job ExitCode
    runUntilExit = do
      runConfig <- liftIO $ atomically readRunConfig
      J.race (runDevServer runConfig) (liftIO $ waitForRunConfigChange runConfig) >>= \case
        Left exitCode -> return exitCode
        Right () -> do
          J.emitOutput Stdout "Restarting the app with its new settings...\n"
          runUntilExit

    waitForRunConfigChange :: ProjectRunConfig -> IO ()
    waitForRunConfigChange runConfig =
      atomically $ readRunConfig >>= check . (/= runConfig)

    runDevServer :: ProjectRunConfig -> J.Job ExitCode
    runDevServer runConfig =
      J.fromProc
        . J.addEnvVarsOverride (("NODE_ENV", "development") : makeEnvVars runConfig)
        -- Vite only enables its keyboard shortcuts when its stdin is a TTY.
        . J.markInteractive
        $ NodeCommand.proc waspProjectDir WebAppNodeCommands.runDevServer

-- | Calls 'onJobsQuietDown' every time the job goes quiet: it emits some
-- output, and then nothing for 5 seconds. Stops listening once the job
-- finishes.
withJobsQuietDownListener :: IO () -> J.Job a -> J.Job a
withJobsQuietDownListener onJobsQuietDown job = do
  jobOutputSignal <- liftIO newEmptyMVar
  either id absurd
    <$> J.race
      (J.observeOutput (\_ _ -> void $ tryPutMVar jobOutputSignal ()) job)
      (liftIO $ listenForJobsQuietDown jobOutputSignal onJobsQuietDown)

listenForJobsQuietDown :: MVar () -> IO () -> IO Void
listenForJobsQuietDown jobOutputSignal onJobsQuietDown = forever $ do
  waitForJobOutput
  waitForPeriodOfSilence
  onJobsQuietDown
  where
    waitForJobOutput = takeMVar jobOutputSignal
    waitForPeriodOfSilence = do
      jobOutputOrTimeout <- waitForJobOutput `Async.race` threadDelay (secondsToMicroSeconds 5)
      case jobOutputOrTimeout of
        Left _ -> waitForPeriodOfSilence
        Right _ -> return ()
