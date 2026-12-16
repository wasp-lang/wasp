module Wasp.Cli.Console.Internal.TerminalReporter
  ( makeTerminalReporter,
  )
where

import Wasp.Cli.Console.Internal.OutputStyle (getOutputStyle, renderInOutputStyle)
import Wasp.Cli.Shell (Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Message qualified as Msg
import Wasp.Reporter (Reporter (..))
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle qualified as TextStyle

makeTerminalReporter :: Shell -> OutputStream -> Reporter
makeTerminalReporter shell messageStream = Reporter {send = writeTerminalLine . renderInOutputStyle outputStyle . renderMessage}
  where
    outputStyle = getOutputStyle shell messageStream
    writeTerminalLine = case messageStream of
      Stdout -> Shell.writeLine shell
      Stderr -> Shell.writeErrorLine shell

renderMessage :: Msg.Message -> String
renderMessage (Msg.Info msg) =
  waspSays msg
renderMessage (Msg.Start msg) =
  waspSays $ asWaspStartMessage msg
renderMessage (Msg.Success msg) =
  waspSays $ asWaspSuccessMessage msg
renderMessage (Msg.Failure title msg) =
  waspScreams $ asWaspFailureMessage (title ++ ":") ++ msg
renderMessage (Msg.Warning title msg) =
  waspWarns $ asWaspWarningMessage (title ++ ":") ++ msg

waspSays :: String -> String
waspSays what = TextStyle.applyStyles [TextStyle.Yellow] what

waspWarns :: String -> String
waspWarns what = TextStyle.applyStyles [TextStyle.Magenta] what

waspScreams :: String -> String
waspScreams what = TextStyle.applyStyles [TextStyle.Red] what

asWaspStartMessage :: String -> String
asWaspStartMessage = waspMessageWithEmoji "🐝"

asWaspSuccessMessage :: String -> String
asWaspSuccessMessage = waspMessageWithEmoji "✅"

asWaspWarningMessage :: String -> String
asWaspWarningMessage str = concat ["\n", waspMessageWithEmoji "👀" errorStr, "\n"]
  where
    errorStr = "[Warning] " ++ str

asWaspFailureMessage :: String -> String
-- Add a bit more padding on errors for more pronounced
-- visibility and better display of any following error context.
asWaspFailureMessage str = concat ["\n", waspMessageWithEmoji "❌" errorStr, "\n"]
  where
    errorStr = "[Error] " ++ str

waspMessageWithEmoji :: String -> String -> String
waspMessageWithEmoji emoji message = concat ["\n", prefix, " ", message, " ", suffix, "\n"]
  where
    prefix = emoji ++ " ---"
    prefixAndMessageLength = length prefix + length message
    idealLength = 80
    -- Pad suffix until returned message is the ideal length. However, if we have to go
    -- beyond ideal length due to input length, just use 3 at the end to match the prefix.
    rightPadLength = max 3 (idealLength - prefixAndMessageLength)
    suffix = concat (replicate rightPadLength "-")
