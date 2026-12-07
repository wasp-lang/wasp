module Wasp.Cli.Console
  ( Console (..),
    initConsole,
    Shell,
    newStdShell,
    PromptInputEnded (..),
  )
where

import Wasp.Cli.Console.Internal.Shell (PromptInputEnded (..), Shell, newStdShell)
import qualified Wasp.Cli.Console.Internal.Shell as Shell
import Wasp.Cli.Console.Internal.ShellReporter (makeShellReporter)
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Util.IO.Process (WriteOutput)

-- | Everything the CLI uses to talk to the user. There is a single one, created
-- at startup and handed down to the code that needs it.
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
      { reporter = makeShellReporter shell,
        writeRawOutput = Shell.writeRawOutput shell,
        prompter = makeTerminalPrompter <$> interactiveTerminal,
        checkIfOutputIsAttended = Shell.isStdoutATerminal shell
      }
