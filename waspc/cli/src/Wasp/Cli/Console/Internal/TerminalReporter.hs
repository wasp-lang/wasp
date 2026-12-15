module Wasp.Cli.Console.Internal.TerminalReporter
  ( makeTerminalReporter,
    renderMessage,
  )
where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, intercalate)
import Wasp.Cli.Console.Internal.OutputStyle (OutputStyle (..), renderInOutputStyle)
import Wasp.Message qualified as Msg
import Wasp.Reporter (Reporter (..))
import Wasp.Util (indent)
import Wasp.Util.TextStyle qualified as TextStyle

-- | The interactive reporter ('Styled') is for a terminal that a user is
-- looking at. The plain one is for output that ends up in a file, a pipe, or a
-- terminal that can't show styles.
makeTerminalReporter :: (String -> IO ()) -> OutputStyle -> Reporter
makeTerminalReporter writeTerminalLine outputStyle = Reporter {send = writeTerminalLine . renderMessage outputStyle}

renderMessage :: OutputStyle -> Msg.Message -> String
renderMessage outputStyle =
  renderInOutputStyle outputStyle . \case
    Msg.Info text -> text
    Msg.Start text -> "▶ " ++ text
    Msg.Success text -> TextStyle.styleSuccess "✔" ++ " " ++ text
    Msg.TaskFailed text -> TextStyle.styleError "✖" ++ " " ++ text
    Msg.Failure headline details -> renderLabeledMessage errorLabel headline details
    Msg.Warning headline details -> renderLabeledMessage warningLabel headline details
  where
    errorLabel = renderLabel outputStyle TextStyle.styleError TextStyle.styleErrorLabel "ERROR"
    warningLabel = renderLabel outputStyle TextStyle.styleWarning TextStyle.styleWarningLabel "WARNING"

renderLabeledMessage :: String -> String -> String -> String
renderLabeledMessage label headline details =
  intercalate "\n" $ (label ++ " " ++ TextStyle.styleTitle headline) : [indent 2 trimmedDetails | not (null trimmedDetails)]
  where
    trimmedDetails = dropWhileEnd isSpace details

-- | The label stands on a coloured background. Where that can't be shown, a
-- colon sets it apart from the text after it.
renderLabel :: OutputStyle -> (String -> String) -> (String -> String) -> String -> String
renderLabel Styled styleSymbol styleLabel labelName = styleSymbol labelSymbol ++ " " ++ styleLabel (" " ++ labelName ++ " ")
renderLabel Plain _ _ labelName = labelSymbol ++ " " ++ labelName ++ ":"

labelSymbol :: String
labelSymbol = "!"
