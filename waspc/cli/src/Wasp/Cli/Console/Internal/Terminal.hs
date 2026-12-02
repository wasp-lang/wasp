-- | The only module that works with stdout, stdin and stderr. Everything Wasp
-- writes to the terminal or reads from it goes through here. Only
-- "Wasp.Cli.Console" and the modules next to this one use it, to build what
-- the console hands out to the rest of the code.
--
-- A lint rule in @.hlint.yaml@ keeps the other modules away from the three
-- handles and from the functions that use them without naming them (e.g.
-- 'putStrLn'). See https://github.com/wasp-lang/wasp/issues/5493 for details.
module Wasp.Cli.Console.Internal.Terminal
  ( Terminal,
    newTerminal,
    writeLine,
    writeToStdout,
    writeRawOutput,
    InteractiveTerminal,
    getInteractiveTerminal,
    isOutputTerminal,
    isPromptInputEOF,
    putStrFlush,
    readLine,
  )
where

import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hIsTerminalDevice, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (ioeGetHandle, isEOFError)
import Wasp.Util.IO.Process (OutputStream (..))

-- | The terminal that Wasp runs in. There should only be a single one, created
-- at startup. It stands for the process's stdin, stdout and stderr.
data Terminal = Terminal

newTerminal :: IO Terminal
newTerminal = do
  -- If we don't explicitly set line buffering, the output gets block-buffered
  -- when stdout is not a terminal (e.g. redirected to a file or another program),
  -- so messages from long-running commands don't show up until the command exits.
  hSetBuffering stdout LineBuffering
  return Terminal

writeLine :: Terminal -> String -> IO ()
writeLine Terminal = putStrLn

writeToStdout :: Terminal -> String -> IO ()
writeToStdout Terminal = putStr

writeRawOutput :: Terminal -> OutputStream -> T.Text -> IO ()
writeRawOutput Terminal outputStream output = T.IO.hPutStr outputHandle output >> hFlush outputHandle
  where
    outputHandle = getOutputStreamHandle outputStream

getOutputStreamHandle :: OutputStream -> Handle
getOutputStreamHandle Stdout = stdout
getOutputStreamHandle Stderr = stderr

newtype InteractiveTerminal = InteractiveTerminal Terminal

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Terminal -> IO (Maybe InteractiveTerminal)
getInteractiveTerminal terminal = do
  isTerminal <- hIsTerminalDevice stdin
  return $
    if isTerminal
      -- If you change the terminal here, change it in `isPromptInputEOF` too.
      then Just $ InteractiveTerminal terminal
      else Nothing

isOutputTerminal :: Terminal -> IO Bool
isOutputTerminal Terminal = hIsTerminalDevice stdout

-- | True for an error caused by the user ending an input (Ctrl+D) while a
-- prompt is waiting for an answer.
isPromptInputEOF :: IOError -> Bool
-- If you change the terminal here, change it in `getInteractiveTerminal` too.
isPromptInputEOF e = isEOFError e && ioeGetHandle e == Just stdin

-- Explicit flush ensures prompt messages are printed immediately on all systems.
putStrFlush :: InteractiveTerminal -> String -> IO ()
putStrFlush (InteractiveTerminal _) msg = do
  putStr msg
  hFlush stdout

readLine :: InteractiveTerminal -> IO String
readLine (InteractiveTerminal _) = getLine
