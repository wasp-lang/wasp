module Wasp.Cli.Console.Internal.TerminalReporter
  ( makeTerminalReporter,
    renderMessage,
  )
where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, intercalate)
import Wasp.Cli.Shell (Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Message qualified as Msg
import Wasp.Problem (ToolOutput (..))
import Wasp.Reporter (Reporter (..))
import Wasp.Util (indent)
import Wasp.Util.IO.Process (OutputStream)
import Wasp.Util.TextStyle qualified as TextStyle

makeTerminalReporter :: Shell -> OutputStream -> Reporter
makeTerminalReporter shell messageStream = Reporter {send = sendMessage}
  where
    sendMessage :: Msg.Message -> IO ()
    sendMessage = \case
      Msg.TaskStarted taskText -> announceTask taskText
      Msg.TaskSucceeded taskText -> concludeTask >> writeMessage (Msg.TaskSucceeded taskText)
      Msg.TaskFailed taskText -> concludeTask >> writeMessage (Msg.TaskFailed taskText)
      Msg.TaskInterrupted -> concludeTask
      message -> writeMessage message

    writeMessage = Shell.writeLine shell messageStream . renderMessage

    -- Where the live line can be shown, a running task is on it, which leaves
    -- nothing behind. Elsewhere it gets a line that stays.
    (announceTask, concludeTask)
      | Shell.canShowLiveLine shell messageStream = (Shell.showLiveLine shell messageStream, Shell.hideLiveLine shell)
      | otherwise = (writeMessage . Msg.TaskStarted, return ())

renderMessage :: Msg.Message -> String
renderMessage = \case
  Msg.Info text -> text
  Msg.TaskStarted text -> "▶ " ++ text
  Msg.TaskSucceeded text -> TextStyle.styleSuccess "✔ DONE" ++ " " ++ text
  Msg.TaskFailed text -> TextStyle.styleError "✖ FAILED" ++ " " ++ text
  -- An interrupted task leaves no line.
  Msg.TaskInterrupted -> ""
  Msg.Failure headline details maybeToolOutput ->
    renderLabeledMessage errorLabel headline $ details `followedBy` maybe "" (renderToolOutput TextStyle.styleError) maybeToolOutput
  Msg.Warning headline details maybeToolOutput ->
    renderLabeledMessage warningLabel headline $ details `followedBy` maybe "" (renderToolOutput TextStyle.styleWarning) maybeToolOutput
  where
    errorLabel = renderProblemLabel TextStyle.styleError styleErrorLabel "ERROR"
    warningLabel = renderProblemLabel TextStyle.styleWarning styleWarningLabel "WARNING"

    styleErrorLabel = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Reverse, TextStyle.Red]
    styleWarningLabel = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Reverse, TextStyle.Yellow]

    followedBy "" text = text
    followedBy text "" = text
    followedBy text moreText = text ++ "\n" ++ moreText

renderLabeledMessage :: String -> String -> String -> String
renderLabeledMessage label headline details =
  intercalate "\n" $ (label ++ " " ++ TextStyle.styleTitle headline) : [indent 2 trimmedDetails | not (null trimmedDetails)]
  where
    -- Details that come from a tool or an exception often end with a line
    -- break, which would show up as an empty line after the message.
    trimmedDetails = dropWhileEnd isSpace details

-- | Shows what the tool printed behind a gutter, which sets it apart from what
-- Wasp itself says.
renderToolOutput :: (String -> String) -> ToolOutput -> String
renderToolOutput styleGutter failedToolOutput =
  intercalate "\n" $
    ("Output of " ++ TextStyle.styleCode failedToolOutput.command ++ ":")
      : map renderOutputLine (lines failedToolOutput.output)
      ++ [styleGutter "└─" ++ " exited with code " ++ show failedToolOutput.exitCode]
  where
    renderOutputLine "" = styleGutter "│"
    renderOutputLine outputLine = styleGutter "│" ++ " " ++ outputLine

-- | The spaces around the name widen the background that @styleLabel@ gives it.
renderProblemLabel :: (String -> String) -> (String -> String) -> String -> String
renderProblemLabel styleSymbol styleLabel labelName = styleSymbol problemLabelSymbol ++ " " ++ styleLabel (" " ++ labelName ++ " ")

problemLabelSymbol :: String
problemLabelSymbol = "!"
