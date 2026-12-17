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
    writeErrorLine,
    writeOutput,
    writeErrorOutput,
    InteractiveTerminal,
    getInteractiveTerminal,
    displayLine,
    ask,
    isOutputATerminal,
    isErrorOutputATerminal,
    PromptInputEnded (..),
  )
where

import Control.Exception qualified as E
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as T.IO
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hPutStrLn, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)

data Shell = Shell
  { input :: Handle,
    output :: Handle,
    errorOutput :: Handle,
    -- | Whether each of the three is a terminal, checked once when the shell
    -- is created. 'Nothing' means that the check failed. Whoever asks decides
    -- what that means for them.
    isInputTerminal :: Maybe Bool,
    isOutputTerminal :: Maybe Bool,
    isErrorOutputTerminal :: Maybe Bool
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
  return
    Shell
      { input = inputHandle,
        output = outputHandle,
        errorOutput = errorOutputHandle,
        isInputTerminal,
        isOutputTerminal,
        isErrorOutputTerminal
      }
  where
    checkIfTerminal :: Handle -> IO (Maybe Bool)
    checkIfTerminal handle = (Just <$> hIsTerminalDevice handle) `E.catch` \(_ :: IOError) -> return Nothing

writeLine :: Shell -> String -> IO ()
writeLine shell = hPutStrLn shell.output

writeErrorLine :: Shell -> String -> IO ()
writeErrorLine shell = hPutStrLn shell.errorOutput

writeOutput :: Shell -> T.Text -> IO ()
writeOutput shell = writeAndFlush shell.output

writeErrorOutput :: Shell -> T.Text -> IO ()
writeErrorOutput shell = writeAndFlush shell.errorOutput

writeAndFlush :: Handle -> T.Text -> IO ()
writeAndFlush handle text = T.IO.hPutStr handle text >> hFlush handle

-- | A shell with a person at it. We can show them something and ask them for
-- an answer.
newtype InteractiveTerminal = InteractiveTerminal Shell

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> Maybe InteractiveTerminal
getInteractiveTerminal shell
  | shell.isInputTerminal == Just True = Just $ InteractiveTerminal shell
  | otherwise = Nothing

displayLine :: InteractiveTerminal -> String -> IO ()
displayLine (InteractiveTerminal shell) line =
  -- Explicit flush ensures prompt messages are printed immediately on all systems.
  writeOutput shell . T.pack $ line ++ "\n"

-- | Shows the text and reads the answer that the person types after it, on the
-- same line.
ask :: InteractiveTerminal -> String -> IO String
ask (InteractiveTerminal shell) text = do
  -- Explicit flush ensures prompt messages are printed immediately on all systems.
  writeOutput shell $ T.pack text
  readLine shell

isOutputATerminal :: Shell -> Maybe Bool
isOutputATerminal shell = shell.isOutputTerminal

isErrorOutputATerminal :: Shell -> Maybe Bool
isErrorOutputATerminal shell = shell.isErrorOutputTerminal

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
