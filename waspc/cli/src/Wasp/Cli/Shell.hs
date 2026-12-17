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
    writeLine,
    showsStyles,
    write,
    isTerminal,
    InteractiveTerminal,
    getInteractiveTerminal,
    writePrompt,
    showsPromptStyles,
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
    outputCapabilities :: Capabilities,
    errorOutputCapabilities :: Capabilities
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
  outputCapabilities <- decideCapabilities <$> getSurroundings inputHandle outputHandle
  errorOutputCapabilities <- decideCapabilities <$> getSurroundings inputHandle errorOutputHandle
  return
    Shell
      { input = inputHandle,
        output = outputHandle,
        errorOutput = errorOutputHandle,
        outputCapabilities,
        errorOutputCapabilities
      }

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Handle -> Handle -> IO Surroundings
getSurroundings inputHandle outputHandle = do
  isInputTerminal <- hIsTerminalDevice inputHandle
  isOutputTerminal <- hIsTerminalDevice outputHandle
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return Surroundings {isInputTerminal, isOutputTerminal, isOnCi, terminalType, noColor}

getCapabilities :: Shell -> OutputStream -> Capabilities
getCapabilities shell Stdout = shell.outputCapabilities
getCapabilities shell Stderr = shell.errorOutputCapabilities

-- | Whether the styles of a text written to the stream are shown.
showsStyles :: Shell -> OutputStream -> Bool
showsStyles shell outputStream = (getCapabilities shell outputStream).canStyleOutput

writeLine :: Shell -> OutputStream -> String -> IO ()
writeLine shell outputStream = hPutStrLn $ getOutputHandle shell outputStream

-- Explicit flush ensures prompt messages are printed immediately on all systems.
write :: Shell -> OutputStream -> T.Text -> IO ()
write shell outputStream text = T.IO.hPutStr handle text >> hFlush handle
  where
    handle = getOutputHandle shell outputStream

isTerminal :: Shell -> OutputStream -> IO Bool
isTerminal shell outputStream = hIsTerminalDevice $ getOutputHandle shell outputStream

getOutputHandle :: Shell -> OutputStream -> Handle
getOutputHandle shell Stdout = shell.output
getOutputHandle shell Stderr = shell.errorOutput

-- | A shell with someone at it who can answer questions, and the output that
-- the questions are written to.
data InteractiveTerminal = InteractiveTerminal Shell OutputStream

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> OutputStream -> Maybe InteractiveTerminal
getInteractiveTerminal shell promptStream
  | (getCapabilities shell promptStream).canPrompt = Just $ InteractiveTerminal shell promptStream
  | otherwise = Nothing

writePrompt :: InteractiveTerminal -> T.Text -> IO ()
writePrompt (InteractiveTerminal shell promptStream) = write shell promptStream

showsPromptStyles :: InteractiveTerminal -> Bool
showsPromptStyles (InteractiveTerminal shell promptStream) = showsStyles shell promptStream

-- | Thrown when the user ends an input (Ctrl+D) while a prompt is waiting for
-- an answer.
data PromptInputEnded = PromptInputEnded
  deriving (Show)

instance E.Exception PromptInputEnded

readLine :: InteractiveTerminal -> IO String
readLine (InteractiveTerminal shell _) =
  hGetLine shell.input `E.catch` \(e :: IOError) -> do
    when (isEOFError e) $ E.throwIO PromptInputEnded
    E.throwIO e
