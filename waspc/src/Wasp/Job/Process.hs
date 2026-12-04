module Wasp.Job.Process
  ( fromProc,
  )
where

import qualified Control.Concurrent.Async as Async
import Control.Exception (onException)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Conduit (runConduit, (.|))
import qualified Data.Conduit.Binary as CB
import qualified Data.Conduit.List as CL
import qualified Data.Conduit.Text as CT
import Data.Text (Text)
import System.Exit (ExitCode)
import System.IO (Handle, hClose)
import qualified System.Process as P
import System.Timeout (timeout)
import Wasp.Job.Common (Job (..))
import Wasp.Job.CreateProcess (CreateJobProcess, asCreateProcess)
import Wasp.Util (secondsToMicroSeconds)
import Wasp.Util.IO.Process (OutputStream (..))

-- | Runs the process to completion, emitting its stdout and stderr as the job's
-- output, and returns its exit code once all of it has been emitted.
fromProc :: CreateJobProcess -> Job ExitCode
fromProc jobProcess = Job $ do
  process <- liftIO $ asCreateProcess jobProcess
  sink <- ask
  liftIO $ run (sink Nothing) process

-- | Runs the process while forwarding its output to the given function.
-- Returns its exit code once the process has exited and all of its output has
-- been forwarded.
-- In case of exception, tries to ensure both process termination and all
-- output forwarding happens, with a reasonable timeout.
run :: (OutputStream -> Text -> IO ()) -> P.CreateProcess -> IO ExitCode
run emit process =
  P.withCreateProcess process {P.std_out = P.CreatePipe, P.std_err = P.CreatePipe} $
    \stdinHandle stdoutHandle stderrHandle processHandle -> do
      mapM_ hClose stdinHandle
      -- Waiting for the process to exit and forwarding its output each run in
      -- their own thread, so that they keep going if this thread is stopped,
      -- since the handler below still waits for them.
      -- The exit waiting one is never cancelled (`async`, not `withAsync`),
      -- because cancelling `waitForProcess` just as the process exits loses
      -- the exit code.
      processExitWaitingThread <- Async.async $ P.waitForProcess processHandle
      Async.withAsync (forwardAllOutput stdoutHandle stderrHandle) $ \processOutputForwardingThread ->
        (fst <$> Async.waitBoth processExitWaitingThread processOutputForwardingThread) `onException` do
          P.terminateProcess processHandle
          waitAtMost maxProcessExitWaitMicroseconds processExitWaitingThread
          waitAtMost outputDrainTimeoutMicroseconds processOutputForwardingThread
  where
    forwardAllOutput stdoutHandle stderrHandle =
      Async.concurrently_
        (forwardOutput (emit Stdout) stdoutHandle)
        (forwardOutput (emit Stderr) stderrHandle)

    waitAtMost microseconds thread = void $ timeout microseconds $ Async.waitCatch thread

-- | The longest a job that is stopped waits for its process to exit. Usually it
-- exits much sooner, and the job stops right then. The wait is bounded because
-- the process can ignore the signal.
maxProcessExitWaitMicroseconds :: Int
maxProcessExitWaitMicroseconds = secondsToMicroSeconds 5

-- | How long a job that is stopped still emits the output of its process
-- for. It's bounded because the process's children can keep its output open.
outputDrainTimeoutMicroseconds :: Int
outputDrainTimeoutMicroseconds = secondsToMicroSeconds 1

forwardOutput :: (Text -> IO ()) -> Maybe Handle -> IO ()
forwardOutput _ Nothing = return ()
forwardOutput emit (Just handle) =
  runConduit $
    CB.sourceHandle handle .| CT.decodeUtf8Lenient .| CL.mapM_ emit
