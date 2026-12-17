-- | The only module that works with stdout, stdin and stderr. Everything Wasp
-- writes to them or reads from them goes through here.
--
-- A lint rule in @.hlint.yaml@ keeps the other modules away from the three
-- handles and from the functions that use them without naming them (e.g.
-- 'putStrLn'). See https://github.com/wasp-lang/wasp/issues/5493 for details.
module Wasp.Cli.Shell
  ( Shell,
    newStdShell,
    newShellWith,
    Output,
    getOutput,
    showsStyles,
    writeLine,
    write,
    isTerminal,
    InteractiveTerminal,
    getInteractiveTerminal,
    getPromptOutput,
    PromptInputEnded (..),
    readLine,
  )
where

import Control.Exception qualified as E
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as T.IO
import System.Environment (lookupEnv)
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hPutStrLn, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import Wasp.Cli.Shell.Capabilities (Capabilities (..), Surroundings (..), decideCapabilities)
import Wasp.Util (checkIfOnCi)
import Wasp.Util.IO.Process (OutputStream (..))

data Shell = Shell
  { input :: Handle,
    output :: Handle,
    errorOutput :: Handle,
    capabilities :: Capabilities
  }

-- | Access to the Wasp process's stdin, stdout and stderr. There should only
-- be a single one, created at startup.
newStdShell :: IO Shell
newStdShell = newShellWith stdin stdout stderr

newShellWith :: Handle -> Handle -> Handle -> IO Shell
newShellWith inputHandle outputHandle errorOutputHandle = do
  -- If we don't explicitly set line buffering, the output gets block-buffered
  -- when stdout is not a terminal (e.g. redirected to a file or another program),
  -- so messages from long-running commands don't show up until the command exits.
  hSetBuffering outputHandle LineBuffering
  capabilities <- decideCapabilities <$> getSurroundings inputHandle outputHandle errorOutputHandle
  return
    Shell
      { input = inputHandle,
        output = outputHandle,
        errorOutput = errorOutputHandle,
        capabilities
      }

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Handle -> Handle -> Handle -> IO Surroundings
getSurroundings inputHandle outputHandle errorOutputHandle = do
  isInputTerminal <- hIsTerminalDevice inputHandle
  isOutputTerminal <- hIsTerminalDevice outputHandle
  isErrorOutputTerminal <- hIsTerminalDevice errorOutputHandle
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return Surroundings {isInputTerminal, isOutputTerminal, isErrorOutputTerminal, isOnCi, terminalType, noColor}

-- | One of the two places a shell writes to, and whether it shows text styles.
data Output = Output Handle Bool

getOutput :: Shell -> OutputStream -> Output
getOutput shell Stdout = Output shell.output shell.capabilities.canStyleOutput
getOutput shell Stderr = Output shell.errorOutput shell.capabilities.canStyleErrorOutput

showsStyles :: Output -> Bool
showsStyles (Output _ canStyle) = canStyle

writeLine :: Output -> String -> IO ()
writeLine (Output handle _) = hPutStrLn handle

-- Explicit flush ensures prompt messages are printed immediately on all systems.
write :: Output -> T.Text -> IO ()
write (Output handle _) text = T.IO.hPutStr handle text >> hFlush handle

isTerminal :: Output -> IO Bool
isTerminal (Output handle _) = hIsTerminalDevice handle

newtype InteractiveTerminal = InteractiveTerminal Shell

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> Maybe InteractiveTerminal
getInteractiveTerminal shell
  | shell.capabilities.canPrompt = Just $ InteractiveTerminal shell
  | otherwise = Nothing

getPromptOutput :: InteractiveTerminal -> Output
getPromptOutput (InteractiveTerminal shell) = getOutput shell Stdout

-- | Thrown when the user ends an input (Ctrl+D) while a prompt is waiting for
-- an answer.
data PromptInputEnded = PromptInputEnded
  deriving (Show)

instance E.Exception PromptInputEnded

readLine :: InteractiveTerminal -> IO String
readLine (InteractiveTerminal shell) =
  hGetLine shell.input `E.catch` \(e :: IOError) -> do
    when (isEOFError e) $ E.throwIO PromptInputEnded
    E.throwIO e
