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
    displayLine,
    ask,
    showsTerminalStyles,
    PromptInputEnded (..),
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
    -- | Whether each of the two outputs is a terminal, checked once when the
    -- shell is created. 'Nothing' means that the check failed. Whoever asks
    -- decides what that means for them.
    isOutputTerminal :: Maybe Bool,
    isErrorOutputTerminal :: Maybe Bool,
    -- | What can be done through each of the two outputs. Decided once from
    -- the checks above, the input and the environment.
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
  isInputTerminal <- checkIfTerminal inputHandle
  isOutputTerminal <- checkIfTerminal outputHandle
  isErrorOutputTerminal <- checkIfTerminal errorOutputHandle
  outputCapabilities <- decideCapabilities <$> getSurroundings isInputTerminal isOutputTerminal
  errorOutputCapabilities <- decideCapabilities <$> getSurroundings isInputTerminal isErrorOutputTerminal
  return
    Shell
      { input = inputHandle,
        output = outputHandle,
        errorOutput = errorOutputHandle,
        isOutputTerminal,
        isErrorOutputTerminal,
        outputCapabilities,
        errorOutputCapabilities
      }
  where
    checkIfTerminal :: Handle -> IO (Maybe Bool)
    checkIfTerminal handle = (Just <$> hIsTerminalDevice handle) `E.catch` \(_ :: IOError) -> return Nothing

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Maybe Bool -> Maybe Bool -> IO Surroundings
getSurroundings isInputKnownAsTerminal isOutputKnownAsTerminal = do
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return
    Surroundings
      { -- When a check failed, we don't count on there being a terminal.
        isInputTerminal = isInputKnownAsTerminal == Just True,
        isOutputTerminal = isOutputKnownAsTerminal == Just True,
        isOnCi,
        terminalType,
        noColor
      }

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

isTerminal :: Shell -> OutputStream -> Maybe Bool
isTerminal shell Stdout = shell.isOutputTerminal
isTerminal shell Stderr = shell.isErrorOutputTerminal

getOutputHandle :: Shell -> OutputStream -> Handle
getOutputHandle shell Stdout = shell.output
getOutputHandle shell Stderr = shell.errorOutput

-- | A shell with a person at it. We can show them something and ask them for
-- an answer, on the output it was made for.
data InteractiveTerminal = InteractiveTerminal Shell OutputStream

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> OutputStream -> Maybe InteractiveTerminal
getInteractiveTerminal shell outputStream
  | (getCapabilities shell outputStream).canPrompt = Just $ InteractiveTerminal shell outputStream
  | otherwise = Nothing

displayLine :: InteractiveTerminal -> String -> IO ()
displayLine (InteractiveTerminal shell outputStream) line = write shell outputStream . T.pack $ line <> "\n"

-- | Shows the text and reads the answer that the person types after it, on the
-- same line.
ask :: InteractiveTerminal -> String -> IO String
ask (InteractiveTerminal shell outputStream) text = do
  write shell outputStream $ T.pack text
  readLine shell

-- | Whether the styles of a text shown to the person are visible.
showsTerminalStyles :: InteractiveTerminal -> Bool
showsTerminalStyles (InteractiveTerminal shell outputStream) = showsStyles shell outputStream

-- | Thrown when the user ends an input (Ctrl+D) while a prompt is waiting for
-- an answer.
data PromptInputEnded = PromptInputEnded
  deriving (Show)

instance E.Exception PromptInputEnded

readLine :: Shell -> IO String
readLine shell =
  hGetLine shell.input `E.catch` \(e :: IOError) -> do
    when (isEOFError e) $ E.throwIO PromptInputEnded
    E.throwIO e
