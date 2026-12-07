-- | The only module that works with stdout, stdin and stderr. Everything Wasp
-- writes to them or reads from them goes through here. Only
-- "Wasp.Cli.Console" and the modules next to this one use it, to build what
-- the console hands out to the rest of the code.
--
-- A lint rule in @.hlint.yaml@ keeps the other modules away from the three
-- handles and from the functions that use them without naming them (e.g.
-- 'putStrLn'). See https://github.com/wasp-lang/wasp/issues/5493 for details.
module Wasp.Cli.Console.Internal.Shell
  ( Shell,
    newShell,
    writeLine,
    writeToStdout,
    writeRawOutput,
    InteractiveTerminal,
    getInteractiveTerminal,
    getShell,
    isStdoutATerminal,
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

-- | Access to the Wasp process's stdin, stdout and stderr. There should only
-- be a single one, created at startup.
data Shell = Shell

newShell :: IO Shell
newShell = do
  -- If we don't explicitly set line buffering, the output gets block-buffered
  -- when stdout is not a terminal (e.g. redirected to a file or another program),
  -- so messages from long-running commands don't show up until the command exits.
  hSetBuffering stdout LineBuffering
  return Shell

writeLine :: Shell -> String -> IO ()
writeLine Shell = putStrLn

writeToStdout :: Shell -> String -> IO ()
writeToStdout Shell = putStr

writeRawOutput :: Shell -> OutputStream -> T.Text -> IO ()
writeRawOutput Shell outputStream output = T.IO.hPutStr outputHandle output >> hFlush outputHandle
  where
    outputHandle = getOutputStreamHandle outputStream

getOutputStreamHandle :: OutputStream -> Handle
getOutputStreamHandle Stdout = stdout
getOutputStreamHandle Stderr = stderr

newtype InteractiveTerminal = InteractiveTerminal Shell

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> IO (Maybe InteractiveTerminal)
getInteractiveTerminal shell = do
  -- If you change the handle here, change it in `isPromptInputEOF` too.
  isTerminal <- hIsTerminalDevice stdin
  return $
    if isTerminal
      then Just $ InteractiveTerminal shell
      else Nothing

getShell :: InteractiveTerminal -> Shell
getShell (InteractiveTerminal shell) = shell

isStdoutATerminal :: Shell -> IO Bool
isStdoutATerminal Shell = hIsTerminalDevice stdout

-- | True for an error caused by the user ending an input (Ctrl+D) while a
-- prompt is waiting for an answer.
isPromptInputEOF :: IOError -> Bool
-- If you change the handle here, change it in `getInteractiveTerminal` too.
isPromptInputEOF e = isEOFError e && ioeGetHandle e == Just stdin

-- Explicit flush ensures prompt messages are printed immediately on all systems.
putStrFlush :: Shell -> String -> IO ()
putStrFlush Shell msg = do
  putStr msg
  hFlush stdout

readLine :: Shell -> IO String
readLine Shell = getLine
