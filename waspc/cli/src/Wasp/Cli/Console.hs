module Wasp.Cli.Console
  ( Console (..),
    newConsoleViaShell,
    PromptInputEnded (..),
  )
where

import Data.Text qualified as T
import Wasp.Cli.Console.Internal.StyledOutput (writeStyled)
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Shell (PromptInputEnded (..), Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Reporter (Reporter (..))
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)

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
    { reporter = makeTerminalReporter messageOutput,
      writeRawOutput = writeRawOutputToShell shell,
      writeData = writeDataToShell shell,
      prompter = makeTerminalPrompter <$> Shell.getInteractiveTerminal shell,
      checkIfOutputIsAttended = Shell.isTerminal messageOutput
    }
  where
    messageOutput = Shell.getOutput shell messageStream

writeRawOutputToShell :: Shell -> WriteOutput
writeRawOutputToShell shell = writeStyled . Shell.getOutput shell

writeDataToShell :: Shell -> String -> IO ()
writeDataToShell shell = Shell.write (Shell.getOutput shell Stdout) . T.pack
