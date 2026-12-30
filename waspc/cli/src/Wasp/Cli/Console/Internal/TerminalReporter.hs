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
import Wasp.Reporter (Reporter (..))
import Wasp.Util (indent)
import Wasp.Util.IO.Process (OutputStream)
import Wasp.Util.TextStyle qualified as TextStyle

makeTerminalReporter :: Shell -> OutputStream -> Reporter
makeTerminalReporter shell messageStream = Reporter {send = Shell.writeLine shell messageStream . renderMessage}

renderMessage :: Msg.Message -> String
renderMessage = \case
  Msg.Info text -> text
  Msg.Task taskMessage -> renderTaskMessage taskMessage
  Msg.Failure headline details -> renderProblem errorLabel headline details
  Msg.Warning headline details -> renderProblem warningLabel headline details
  where
    errorLabel = renderProblemLabel TextStyle.Red "ERROR"
    warningLabel = renderProblemLabel TextStyle.Yellow "WARNING"

renderTaskMessage :: Msg.TaskMessage -> String
renderTaskMessage = \case
  Msg.TaskStarted text -> "▶ " ++ text
  Msg.TaskSucceeded text -> TextStyle.styleSuccess "✔ DONE" ++ " " ++ text
  Msg.TaskFailed text -> TextStyle.styleError "✖ FAILED" ++ " " ++ text

renderProblem :: String -> String -> String -> String
renderProblem label headline details = intercalate "\n" (headlineLine : detailsLines)
  where
    headlineLine = label ++ " " ++ TextStyle.styleTitle headline
    detailsLines = [indent 2 trimmedDetails | not (null trimmedDetails)]
    -- Details that come from a tool or an exception often end with a line
    -- break, which would show up as an empty line after the message.
    trimmedDetails = dropWhileEnd isSpace details

renderProblemLabel :: TextStyle.Style -> String -> String
renderProblemLabel color name = symbol ++ " " ++ badge
  where
    symbol = TextStyle.applyStyles [TextStyle.Bold, color] "!"
    -- The spaces around the name widen the background that the reverse style gives it.
    badge = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Reverse, color] (" " ++ name ++ " ")
