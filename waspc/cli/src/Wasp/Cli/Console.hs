module Wasp.Cli.Console
  ( Console (..),
    initConsole,
    isPromptInputEOF,
  )
where

import Control.Monad.Except (catchError)
import Wasp.Cli.Console.Internal.Terminal (isPromptInputEOF)
import qualified Wasp.Cli.Console.Internal.Terminal as Terminal
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Util.IO.Process (WriteOutput)

-- | Everything the CLI uses to talk to the user. There is a single one, created
-- at startup and handed down to the code that needs it.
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
    isOutputShownInTerminal :: Bool
  }

initConsole :: IO Console
initConsole = do
  terminal <- Terminal.newTerminal
  interactiveTerminal <- Terminal.getInteractiveTerminal terminal
  isOutputTerminal <- Terminal.isOutputTerminal terminal `catchError` const (return True)
  return
    Console
      { reporter = makeTerminalReporter terminal,
        writeRawOutput = Terminal.writeRawOutput terminal,
        writeData = Terminal.writeToStdout terminal,
        prompter = makeTerminalPrompter <$> interactiveTerminal,
        isOutputShownInTerminal = isOutputTerminal
      }
