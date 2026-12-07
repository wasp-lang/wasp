module Wasp.Cli.Console
  ( Console (..),
    newConsoleViaShell,
    PromptInputEnded (..),
  )
where

import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Cli.Shell (PromptInputEnded (..), Shell)
import qualified Wasp.Cli.Shell as Shell
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)

-- | Everything the CLI uses to talk to the user.
data Console = Console
  { reporter :: Reporter,
    writeRawOutput :: WriteOutput,
    -- | Missing when there is nobody to answer the questions. The code that
    -- wants to ask one decides what to do then.
    prompter :: Maybe Prompter,
    -- | Whether what Wasp writes ends up in a terminal.
    checkIfOutputIsAttended :: IO Bool
  }

newConsoleViaShell :: Shell -> OutputStream -> IO Console
newConsoleViaShell shell messageStream = do
  interactiveTerminal <- Shell.getInteractiveTerminal shell
  return
    Console
      { reporter = makeTerminalReporter writeMessageLine,
        writeRawOutput = writeRawOutputToShell shell,
        prompter = makeTerminalPrompter <$> interactiveTerminal,
        checkIfOutputIsAttended = isMessageOutputATerminal
      }
  where
    (writeMessageLine, isMessageOutputATerminal) = case messageStream of
      Stdout -> (Shell.writeLine shell, Shell.isOutputATerminal shell)
      Stderr -> (Shell.writeErrorLine shell, Shell.isErrorOutputATerminal shell)

writeRawOutputToShell :: Shell -> WriteOutput
writeRawOutputToShell shell Stdout = Shell.writeOutput shell
writeRawOutputToShell shell Stderr = Shell.writeErrorOutput shell
