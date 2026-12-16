module Wasp.Cli.Console
  ( Console (..),
    newConsoleViaShell,
    PromptInputEnded (..),
  )
where

import Data.Text qualified as T
import Wasp.Cli.Console.Internal.OutputStyle (OutputStyle (..), getOutputStyle)
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Shell (PromptInputEnded (..), Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Reporter (Reporter (..))
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)
import Wasp.Util.TextStyle qualified as TextStyle

-- | Everything the CLI uses to talk to the user.
data Console = Console
  { reporter :: Reporter,
    writeRawOutput :: WriteOutput,
    -- | Writes a command's result (e.g. the Dockerfile), which a program might
    -- read. Unlike everything else, it is written exactly as given, whatever
    -- the output is.
    writeData :: String -> IO (),
    -- | Missing when there is nobody to answer the questions. The code that
    -- wants to ask one decides what to do then.
    prompter :: Maybe Prompter,
    -- | Whether what Wasp writes ends up in a terminal.
    checkIfOutputIsAttended :: IO Bool
  }

newConsoleViaShell :: Shell -> OutputStream -> Console
newConsoleViaShell shell messageStream =
  Console
    { reporter = makeTerminalReporter shell messageStream,
      writeRawOutput = makeWriteRawOutput shell,
      writeData = Shell.writeOutput shell . T.pack,
      prompter = makeTerminalPrompter shell,
      checkIfOutputIsAttended = isMessageOutputATerminal
    }
  where
    isMessageOutputATerminal = case messageStream of
      Stdout -> Shell.isOutputATerminal shell
      Stderr -> Shell.isErrorOutputATerminal shell

makeWriteRawOutput :: Shell -> WriteOutput
makeWriteRawOutput shell outputStream = case getOutputStyle shell outputStream of
  Styled -> writeRawOutputToShell shell outputStream
  Plain -> writeRawOutputToShell shell outputStream . T.pack . TextStyle.stripStyles . T.unpack

writeRawOutputToShell :: Shell -> WriteOutput
writeRawOutputToShell shell Stdout = Shell.writeOutput shell
writeRawOutputToShell shell Stderr = Shell.writeErrorOutput shell
