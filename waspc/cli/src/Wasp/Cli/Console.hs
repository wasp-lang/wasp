module Wasp.Cli.Console
  ( Console (..),
    initConsole,
    isPromptInputEOF,
  )
where

import Wasp.Cli.Console.Internal.Shell (isPromptInputEOF)
import qualified Wasp.Cli.Console.Internal.Shell as Shell
import Wasp.Cli.Console.Internal.ShellReporter (makeShellReporter)
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)

-- | Everything the CLI uses to talk to the user. There is a single one, created
-- at startup and handed down to the code that needs it.
data Console = Console
  { reporter :: Reporter,
    -- | Says the same things as 'reporter', on stderr. It is for a command
    -- whose stdout holds its result (e.g. JSON that another program reads).
    stderrReporter :: Reporter,
    writeRawOutput :: WriteOutput,
    -- | Missing when there is nobody to answer the questions. The code that
    -- wants to ask one decides what to do then.
    prompter :: Maybe Prompter,
    -- | Whether what Wasp writes ends up in a terminal.
    checkIfOutputIsAttended :: IO Bool
  }

initConsole :: IO Console
initConsole = do
  shell <- Shell.newShell
  interactiveTerminal <- Shell.getInteractiveTerminal shell
  return
    Console
      { reporter = makeShellReporter shell Stdout,
        stderrReporter = makeShellReporter shell Stderr,
        writeRawOutput = Shell.writeRawOutput shell,
        prompter = makeTerminalPrompter <$> interactiveTerminal,
        checkIfOutputIsAttended = Shell.isStdoutATerminal shell
      }
