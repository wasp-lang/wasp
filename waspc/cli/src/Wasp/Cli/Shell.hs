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
    write,
    isTerminal,
    InteractiveTerminal,
    getInteractiveTerminal,
    displayLine,
    ask,
    PromptInputEnded (..),
  )
where

import Control.Exception qualified as E
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as T.IO
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hPutStrLn, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import Wasp.Util.IO.Process (OutputStream (..))

data Shell = Shell
  { input :: Handle,
    -- | Whether the input is a terminal, checked once when the shell is
    -- created. 'Nothing' means that the check failed. Whoever asks decides
    -- what that means for them.
    isInputTerminal :: Maybe Bool,
    output :: Output,
    errorOutput :: Output
  }

-- | One of the two places a shell writes to.
data Output = Output
  { handle :: Handle,
    -- | Checked once and with the same meaning as 'isInputTerminal'.
    isATerminal :: Maybe Bool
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
  output <- makeOutput outputHandle
  errorOutput <- makeOutput errorOutputHandle
  return Shell {input = inputHandle, isInputTerminal, output, errorOutput}
  where
    makeOutput :: Handle -> IO Output
    makeOutput handle = do
      isATerminal <- checkIfTerminal handle
      return Output {handle, isATerminal}

    checkIfTerminal :: Handle -> IO (Maybe Bool)
    checkIfTerminal handle = (Just <$> hIsTerminalDevice handle) `E.catch` \(_ :: IOError) -> return Nothing

writeLine :: Shell -> OutputStream -> String -> IO ()
writeLine shell outputStream = hPutStrLn (getOutput shell outputStream).handle

-- Explicit flush ensures prompt messages are printed immediately on all systems.
write :: Shell -> OutputStream -> T.Text -> IO ()
write shell outputStream text = T.IO.hPutStr handle text >> hFlush handle
  where
    handle = (getOutput shell outputStream).handle

isTerminal :: Shell -> OutputStream -> Maybe Bool
isTerminal shell outputStream = (getOutput shell outputStream).isATerminal

getOutput :: Shell -> OutputStream -> Output
getOutput shell Stdout = shell.output
getOutput shell Stderr = shell.errorOutput

-- | A shell with a person at it. We can show them something and ask them for
-- an answer, on the output it was made for.
data InteractiveTerminal = InteractiveTerminal Shell OutputStream

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> OutputStream -> Maybe InteractiveTerminal
getInteractiveTerminal shell outputStream
  | shell.isInputTerminal == Just True = Just $ InteractiveTerminal shell outputStream
  | otherwise = Nothing

displayLine :: InteractiveTerminal -> String -> IO ()
displayLine (InteractiveTerminal shell outputStream) line = write shell outputStream . T.pack $ line <> "\n"

-- | Shows the text and reads the answer that the person types after it, on the
-- same line.
ask :: InteractiveTerminal -> String -> IO String
ask (InteractiveTerminal shell outputStream) text = do
  write shell outputStream $ T.pack text
  readLine shell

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
