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
    writeRawOutput,
    InteractiveTerminal,
    getInteractiveTerminal,
    getShell,
    isStdoutATerminal,
    PromptInputEnded (..),
    putStrFlush,
    readLine,
  )
where

import qualified Control.Exception as E
import Control.Monad (when)
import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hPutStr, hPutStrLn, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import Wasp.Util.IO.Process (OutputStream (..))

-- | Access to the Wasp process's stdin, stdout and stderr. There should only
-- be a single one, created at startup.
data Shell = Shell
  { stdinHandle :: Handle,
    stdoutHandle :: Handle,
    stderrHandle :: Handle
  }

newShell :: IO Shell
newShell = do
  -- If we don't explicitly set line buffering, the output gets block-buffered
  -- when stdout is not a terminal (e.g. redirected to a file or another program),
  -- so messages from long-running commands don't show up until the command exits.
  let shell = Shell {stdinHandle = stdin, stdoutHandle = stdout, stderrHandle = stderr}
  hSetBuffering shell.stdoutHandle LineBuffering
  return shell

writeLine :: Shell -> String -> IO ()
writeLine shell = hPutStrLn shell.stdoutHandle

writeRawOutput :: Shell -> OutputStream -> T.Text -> IO ()
writeRawOutput shell outputStream output = T.IO.hPutStr outputHandle output >> hFlush outputHandle
  where
    outputHandle = getOutputStreamHandle shell outputStream

getOutputStreamHandle :: Shell -> OutputStream -> Handle
getOutputStreamHandle shell Stdout = shell.stdoutHandle
getOutputStreamHandle shell Stderr = shell.stderrHandle

newtype InteractiveTerminal = InteractiveTerminal Shell

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> IO (Maybe InteractiveTerminal)
getInteractiveTerminal shell = do
  isTerminal <- hIsTerminalDevice shell.stdinHandle
  return $
    if isTerminal
      then Just $ InteractiveTerminal shell
      else Nothing

getShell :: InteractiveTerminal -> Shell
getShell (InteractiveTerminal shell) = shell

isStdoutATerminal :: Shell -> IO Bool
isStdoutATerminal shell = hIsTerminalDevice shell.stdoutHandle

-- | Thrown when the user ends an input (Ctrl+D) while a prompt is waiting for
-- an answer.
data PromptInputEnded = PromptInputEnded
  deriving (Show)

instance E.Exception PromptInputEnded

-- Explicit flush ensures prompt messages are printed immediately on all systems.
putStrFlush :: Shell -> String -> IO ()
putStrFlush shell msg = do
  hPutStr shell.stdoutHandle msg
  hFlush shell.stdoutHandle

readLine :: Shell -> IO String
readLine shell =
  hGetLine shell.stdinHandle `E.catch` \(e :: IOError) -> do
    when (isEOFError e) $ E.throwIO PromptInputEnded
    E.throwIO e
