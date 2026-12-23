module Wasp.Cli.Console.Internal.TerminalReporter
  ( makeLiveLineReporter,
    makeLineByLineReporter,
    renderMessage,
  )
where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, intercalate)
import Wasp.Cli.Shell (LiveTerminal, Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Message qualified as Msg
import Wasp.Reporter (Reporter (..))
import Wasp.Util (indent)
import Wasp.Util.IO.Process (OutputStream)
import Wasp.Util.TextStyle qualified as TextStyle

-- | For a person watching a terminal: a running task is on the live line,
-- which leaves nothing behind.
makeLiveLineReporter :: LiveTerminal -> Reporter
makeLiveLineReporter terminal = Reporter {send = sendMessage}
  where
    sendMessage :: Msg.Message -> IO ()
    sendMessage = \case
      Msg.Task taskMessage -> reportTask taskMessage
      message -> writeMessage message

    reportTask :: Msg.TaskMessage -> IO ()
    reportTask = \case
      Msg.TaskStarted taskText -> Shell.showLiveLine terminal taskText
      Msg.TaskInterrupted -> Shell.hideLiveLine terminal
      taskMessage@(Msg.TaskSucceeded _) -> Shell.hideLiveLine terminal >> writeMessage (Msg.Task taskMessage)
      taskMessage@(Msg.TaskFailed _) -> Shell.hideLiveLine terminal >> writeMessage (Msg.Task taskMessage)

    writeMessage = Shell.writeLineAboveLiveLine terminal . renderMessage

-- | For a file, a pipe, CI or a terminal that can't redraw a line: every
-- message is a line that stays.
makeLineByLineReporter :: Shell -> OutputStream -> Reporter
makeLineByLineReporter shell messageStream = Reporter {send = Shell.writeLine shell messageStream . renderMessage}

renderMessage :: Msg.Message -> String
renderMessage = \case
  Msg.Info text -> text
  Msg.Task taskMessage -> renderTaskMessage taskMessage
  Msg.Failure headline details -> renderLabeledMessage errorLabel headline details
  Msg.Warning headline details -> renderLabeledMessage warningLabel headline details
  where
    errorLabel = renderProblemLabel styleErrorSymbol styleErrorLabel "ERROR"
    warningLabel = renderProblemLabel styleWarningSymbol styleWarningLabel "WARNING"

    styleErrorSymbol = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Red]
    styleWarningSymbol = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Yellow]

    styleErrorLabel = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Reverse, TextStyle.Red]
    styleWarningLabel = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Reverse, TextStyle.Yellow]

renderTaskMessage :: Msg.TaskMessage -> String
renderTaskMessage = \case
  Msg.TaskStarted text -> "▶ " ++ text
  Msg.TaskSucceeded text -> TextStyle.styleSuccess "✔ DONE" ++ " " ++ text
  Msg.TaskFailed text -> TextStyle.styleError "✖ FAILED" ++ " " ++ text
  -- An interrupted task leaves no line.
  Msg.TaskInterrupted -> ""

renderLabeledMessage :: String -> String -> String -> String
renderLabeledMessage label headline details =
  intercalate "\n" $ (label ++ " " ++ TextStyle.styleTitle headline) : [indent 2 trimmedDetails | not (null trimmedDetails)]
  where
    -- Details that come from a tool or an exception often end with a line
    -- break, which would show up as an empty line after the message.
    trimmedDetails = dropWhileEnd isSpace details

-- | The spaces around the name widen the background that @styleLabel@ gives it.
renderProblemLabel :: (String -> String) -> (String -> String) -> String -> String
renderProblemLabel styleSymbol styleLabel labelName = styleSymbol problemLabelSymbol ++ " " ++ styleLabel (" " ++ labelName ++ " ")

problemLabelSymbol :: String
problemLabelSymbol = "!"
