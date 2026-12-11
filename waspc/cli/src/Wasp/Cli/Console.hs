{-# LANGUAGE RankNTypes #-}

module Wasp.Cli.Console
  ( Console (..),
    newConsoleViaShell,
    PromptInputEnded (..),
  )
where

import Control.Monad.Catch (MonadMask, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Maybe (isJust)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import Wasp.Cli.Console.Capabilities (Capabilities (..), Surroundings (..), decideCapabilities)
import Wasp.Cli.Console.Internal.OutputStyle (OutputStyle (..))
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Cli.Shell (InteractiveTerminal, PromptInputEnded (..), Shell)
import qualified Wasp.Cli.Shell as Shell
import Wasp.Util (checkIfOnCi)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)
import qualified Wasp.Util.TextStyle as TextStyle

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
    checkIfOutputIsAttended :: IO Bool,
    -- | Runs an action that writes to the terminal or reads from it on its
    -- own, e.g. a tool that asks the user questions. Wasp keeps its own
    -- changing parts (like a spinner) off the screen until the action ends.
    --
    -- Record dot syntax doesn't work on this field, so call it as
    -- @handOverTerminal console@.
    handOverTerminal :: forall m a. (MonadIO m, MonadMask m) => m a -> m a
  }

newConsoleViaShell :: Shell -> OutputStream -> IO Console
newConsoleViaShell shell messageStream = do
  interactiveTerminal <- Shell.getInteractiveTerminal shell
  capabilities <- decideCapabilities <$> getSurroundings interactiveTerminal isMessageOutputATerminal
  let outputStyle = if capabilities.canStyleOutput then Styled else Plain
  return
    Console
      { reporter = makeTerminalReporter shell writeMessageLine outputStyle,
        writeRawOutput = makeWriteRawOutput shell outputStyle,
        writeData = Shell.writeOutput shell . T.pack,
        prompter = if capabilities.canPrompt then makeTerminalPrompter outputStyle <$> interactiveTerminal else Nothing,
        checkIfOutputIsAttended = isMessageOutputATerminal,
        handOverTerminal =
          bracket_
            (liftIO $ Shell.suspendLiveLine shell)
            (liftIO $ Shell.resumeLiveLine shell)
      }
  where
    (writeMessageLine, isMessageOutputATerminal) = case messageStream of
      Stdout -> (Shell.writeLine shell, Shell.isOutputATerminal shell)
      Stderr -> (Shell.writeErrorLine shell, Shell.isErrorOutputATerminal shell)

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Maybe InteractiveTerminal -> IO Bool -> IO Surroundings
getSurroundings interactiveTerminal checkIfMessageOutputIsATerminal = do
  let isInputTerminal = isJust interactiveTerminal
  isOutputTerminal <- checkIfMessageOutputIsATerminal
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return Surroundings {isInputTerminal, isOutputTerminal, isOnCi, terminalType, noColor}

makeWriteRawOutput :: Shell -> OutputStyle -> WriteOutput
makeWriteRawOutput shell Styled = writeRawOutputToShell shell
makeWriteRawOutput shell Plain = \outputStream -> writeRawOutputToShell shell outputStream . T.pack . TextStyle.stripStyles . T.unpack

writeRawOutputToShell :: Shell -> WriteOutput
writeRawOutputToShell shell Stdout = Shell.writeOutput shell
writeRawOutputToShell shell Stderr = Shell.writeErrorOutput shell
