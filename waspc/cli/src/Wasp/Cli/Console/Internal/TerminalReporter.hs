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
  Msg.Start text -> "▶ " ++ text
  Msg.Done text -> TextStyle.styleSuccess "✔ DONE" ++ " " ++ text
  Msg.Success text -> TextStyle.styleSuccess "✔" ++ " " ++ text
  Msg.TaskFailed text -> TextStyle.styleError "✖ FAILED" ++ " " ++ text
  Msg.Failure headline details -> renderLabeledMessage errorLabel headline details
  Msg.Warning headline details -> renderLabeledMessage warningLabel headline details
  where
    errorLabel = renderLabel TextStyle.styleError styleErrorLabel "ERROR"
    warningLabel = renderLabel TextStyle.styleWarning styleWarningLabel "WARNING"

    styleErrorLabel = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Reverse, TextStyle.Red]
    styleWarningLabel = TextStyle.applyStyles [TextStyle.Bold, TextStyle.Reverse, TextStyle.Yellow]

renderLabeledMessage :: String -> String -> String -> String
renderLabeledMessage label headline details =
  intercalate "\n" $ (label ++ " " ++ TextStyle.styleTitle headline) : [indent 2 trimmedDetails | not (null trimmedDetails)]
  where
    trimmedDetails = dropWhileEnd isSpace details

-- | The label stands on a colored background.
renderLabel :: (String -> String) -> (String -> String) -> String -> String
renderLabel styleSymbol styleLabel labelName = styleSymbol labelSymbol ++ " " ++ styleLabel (" " ++ labelName ++ " ")

labelSymbol :: String
labelSymbol = "!"
