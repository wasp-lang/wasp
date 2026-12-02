-- | The only module that writes Wasp's messages and the jobs' output to the
-- terminal. Only "Wasp.Cli.Console" and the modules next to this one use it,
-- to build what the console hands out to the rest of the code.
--
-- We eventually want to route all terminal communication through this module,
-- making it the only one allowed to work with stdout, stdin and stderr. See
-- https://github.com/wasp-lang/wasp/issues/5493 for details.
module Wasp.Cli.Console.Internal.Shell
  ( Shell,
    newShell,
    writeLine,
    writeRawOutput,
    InteractiveTerminal,
    getInteractiveTerminal,
    isPromptInputEOF,
    putStrFlush,
  )
where

import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import System.IO (Handle, hFlush, hIsTerminalDevice, stderr, stdin, stdout)
import System.IO.Error (ioeGetHandle, isEOFError)
import Wasp.Util.IO.Process (OutputStream (..))

-- | The shell that Wasp runs in. There should only be a single one, created
-- at startup. It stands for the process's stdin, stdout and stderr.
data Shell = Shell

newShell :: IO Shell
newShell = return Shell

writeLine :: Shell -> String -> IO ()
writeLine Shell = putStrLn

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

-- | True for an error caused by the user ending an input (Ctrl+D) while a
-- prompt is waiting for an answer.
isPromptInputEOF :: IOError -> Bool
-- If you change the handle here, change it in `getInteractiveTerminal` too.
isPromptInputEOF e = isEOFError e && ioeGetHandle e == Just stdin

-- Explicit flush ensures prompt messages are printed immediately on all systems.
putStrFlush :: InteractiveTerminal -> String -> IO ()
putStrFlush (InteractiveTerminal _) msg = do
  putStr msg
  hFlush stdout
