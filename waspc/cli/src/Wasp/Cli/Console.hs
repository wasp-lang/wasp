module Wasp.Cli.Console
  ( Console (..),
    initConsole,
    isPromptInputEOF,
  )
where

import Control.Monad.Except (catchError)
import Data.Maybe (isJust)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import Wasp.Cli.Console.Capabilities (Capabilities (..), Surroundings (..), decideCapabilities)
import Wasp.Cli.Console.Internal.OutputStyle (OutputStyle (..))
import Wasp.Cli.Console.Internal.Terminal (InteractiveTerminal, Terminal, isPromptInputEOF)
import qualified Wasp.Cli.Console.Internal.Terminal as Terminal
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Util (checkIfOnCi)
import Wasp.Util.IO.Process (WriteOutput)
import qualified Wasp.Util.TextStyle as TextStyle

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
  capabilities <- decideCapabilities <$> getSurroundings terminal interactiveTerminal
  let outputStyle = if capabilities.canStyleOutput then Styled else Plain
  return
    Console
      { reporter = makeTerminalReporter terminal outputStyle,
        writeRawOutput = makeWriteRawOutput terminal outputStyle,
        writeData = Terminal.writeToStdout terminal,
        prompter = if capabilities.canPrompt then makeTerminalPrompter outputStyle <$> interactiveTerminal else Nothing,
        isOutputShownInTerminal = isOutputTerminal
      }

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Terminal -> Maybe InteractiveTerminal -> IO Surroundings
getSurroundings terminal interactiveTerminal = do
  let isInputTerminal = isJust interactiveTerminal
  isOutputTerminal <- Terminal.isOutputTerminal terminal
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return Surroundings {isInputTerminal, isOutputTerminal, isOnCi, terminalType, noColor}

makeWriteRawOutput :: Terminal -> OutputStyle -> WriteOutput
makeWriteRawOutput terminal Styled = Terminal.writeRawOutput terminal
makeWriteRawOutput terminal Plain = \outputStream -> Terminal.writeRawOutput terminal outputStream . T.pack . TextStyle.stripStyles . T.unpack
