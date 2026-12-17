module Wasp.Cli.Console
  ( Console (..),
    newConsoleViaShell,
    PromptInputEnded (..),
  )
where

import Wasp.Cli.Console.Internal.StyledOutput (writeStyled)
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Shell (PromptInputEnded (..), Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Reporter (Reporter (..))
import Wasp.Util.IO.Process (OutputStream, WriteOutput)

-- | Everything the CLI uses to talk to the user.
data Console = Console
  { reporter :: Reporter,
    writeRawOutput :: WriteOutput,
    -- | Missing when there is nobody to answer the questions. The code that
    -- wants to ask one decides what to do then.
    prompter :: Maybe Prompter,
    -- | Whether what Wasp writes ends up in a terminal. 'Nothing' means that
    -- Wasp couldn't tell.
    isOutputAttended :: Maybe Bool
  }

newConsoleViaShell :: Shell -> OutputStream -> Console
newConsoleViaShell shell messageStream =
  Console
    { reporter = makeTerminalReporter shell messageStream,
      writeRawOutput = writeStyled shell,
      prompter = makeTerminalPrompter <$> Shell.getInteractiveTerminal shell messageStream,
      isOutputAttended = Shell.isTerminal shell messageStream
    }
