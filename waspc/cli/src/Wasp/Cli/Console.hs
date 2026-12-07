module Wasp.Cli.Console
  ( Console (..),
    initConsole,
    PromptInputEnded (..),
  )
where

import Wasp.Cli.Console.Internal.ShellReporter (makeShellReporter)
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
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

initConsole :: Shell -> IO Console
initConsole shell = do
  interactiveTerminal <- Shell.getInteractiveTerminal shell
  return
    Console
      { reporter = makeShellReporter messageOutput,
        writeRawOutput = Shell.write . selectOutput shell,
        prompter = makeTerminalPrompter <$> interactiveTerminal,
        checkIfOutputIsAttended = Shell.isATerminal messageOutput
      }
  where
    messageOutput = Shell.getOutput shell

selectOutput :: Shell -> OutputStream -> Shell.Output
selectOutput shell Stdout = Shell.getOutput shell
selectOutput shell Stderr = Shell.getErrorOutput shell
