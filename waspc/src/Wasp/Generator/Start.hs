module Wasp.Generator.Start
  ( start,
  )
where

import Control.Concurrent (MVar, newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async qualified as Async
import Control.Monad (forever, void)
import Control.Monad.IO.Class (liftIO)
import Data.Void (Void, absurd)
import StrongPath (Abs, Dir, Path')
import System.Exit (ExitCode (..))
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.ServerGenerator.Start (ServerInbox, startServer)
import Wasp.Generator.WebAppGenerator.Start (startWebApp)
import Wasp.Job qualified as J
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.RunConfig (ProjectRunConfig)
import Wasp.Util (secondsToMicroSeconds)
import Wasp.Util.IO.Process (WriteOutput)
import Wasp.Util.TextStyle (styleLiteral)

-- | This is a blocking action, that will start the processes that run web app and server.
--   It will run until the web app exits. The server is kept up to date with the events sent to the given inbox.
--   It also receives 'onJobsQuietDown' IO action, which it executes every time all the processes
--   go quiet (don't produce any stdout/err) for some time (5s), after they have previously
--   produced some output.
start :: WriteOutput -> ProjectRunConfig -> Path' Abs (Dir WaspProjectDir) -> Path' Abs (Dir GeneratedAppDir) -> ServerInbox -> IO () -> IO (Either String ())
start writeOutput projectRunConfig waspProjectDir outDir serverInbox onJobsQuietDown = do
  -- `Left` (the server) is `Void`, because it always gets restarted and never
  -- exits. Only web app can exit normally.
  webAppExitCode <-
    fmap (either absurd id)
      $ J.run writeOutput
      $ withJobsQuietDownListener onJobsQuietDown
      $ J.race
        (J.prefixWith J.Server $ startServer projectRunConfig outDir serverInbox)
        (J.prefixWith J.WebApp $ startWebApp projectRunConfig waspProjectDir)

  return $ Left $ "Web app failed with exit code " ++ styleLiteral (showExitCode webAppExitCode) ++ "."
  where
    showExitCode ExitSuccess = "0"
    showExitCode (ExitFailure code) = show code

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
