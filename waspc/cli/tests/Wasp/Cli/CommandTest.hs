module Wasp.Cli.CommandTest where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.Command (Command, addWarnings, getConsole, reportWarningsAddedBy, runCommand, singleProblemError)
import Wasp.Cli.Console (Console (..))
import Wasp.Message qualified as Msg
import Wasp.Problem (Problem (..))
import Wasp.Reporter (Reporter (..))

spec_reportWarningsAddedBy :: Spec
spec_reportWarningsAddedBy = do
  describe "reportWarningsAddedBy" $ do
    it "reports the warnings of its part once the part is done" $ do
      let command = do
            reportWarningsAddedBy $ do
              addWarnings [warning "first"]
              sendInfo "in the part"
            sendInfo "after the part"
      messagesOf command `shouldReturn` ["info: in the part", "warning: first", "info: after the part"]

    it "leaves the warnings that were added before its part" $ do
      let command = do
            addWarnings [warning "before the part"]
            reportWarningsAddedBy $ addWarnings [warning "in the part"]
            sendInfo "after the part"
      messagesOf command `shouldReturn` ["warning: in the part", "info: after the part", "warning: before the part"]

spec_runCommand :: Spec
spec_runCommand = do
  describe "runCommand" $ do
    it "reports the warnings that nobody has reported once the command succeeds" $ do
      let command = do
            addWarnings [warning "first", warning "second"]
            sendInfo "the last message of the command"
      messagesOf command `shouldReturn` ["info: the last message of the command", "warning: first", "warning: second"]

    it "reports the warnings of a part that failed after the error" $ do
      let command = reportWarningsAddedBy $ do
            addWarnings [warning "first"]
            throwError $ singleProblemError "It failed" ""
      messagesOfFailing command `shouldReturn` ["error: It failed", "warning: first"]

messagesOf :: Command a -> IO [String]
messagesOf command = do
  (console, sentMessagesRef) <- newRecordingConsole
  runCommand console command
  readIORef sentMessagesRef

messagesOfFailing :: Command a -> IO [String]
messagesOfFailing command = do
  (console, sentMessagesRef) <- newRecordingConsole
  runCommand console command `shouldThrow` (== ExitFailure 1)
  readIORef sentMessagesRef

newRecordingConsole :: IO (Console, IORef [String])
newRecordingConsole = do
  sentMessagesRef <- newIORef []
  let console =
        Console
          { reporter = Reporter {send = \message -> modifyIORef' sentMessagesRef (++ [describeMessage message])},
            writeRawOutput = \_ _ -> return (),
            prompter = Nothing,
            isMessageOutputATerminal = Just False,
            handOverTerminal = id
          }
  return (console, sentMessagesRef)

describeMessage :: Msg.Message -> String
describeMessage = \case
  Msg.Info text -> "info: " ++ text
  Msg.Task (Msg.TaskStarted text) -> "started: " ++ text
  Msg.Task (Msg.TaskSucceeded text) -> "succeeded: " ++ text
  Msg.Task (Msg.TaskFailed text) -> "failed: " ++ text
  Msg.Task Msg.TaskInterrupted -> "interrupted"
  Msg.Failure headline _ _ -> "error: " ++ headline
  Msg.Warning headline _ _ -> "warning: " ++ headline

sendInfo :: String -> Command ()
sendInfo text = do
  console <- getConsole
  liftIO $ console.reporter.send $ Msg.Info text

warning :: String -> Problem
warning warningHeadline = Problem {headline = warningHeadline, details = "", toolOutput = Nothing}
