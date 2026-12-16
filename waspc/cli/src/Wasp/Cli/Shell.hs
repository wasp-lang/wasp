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
    writeOutputExactly,
    getCapabilities,
    isOutputATerminal,
    isErrorOutputATerminal,
    PromptInputEnded (..),
    putStrFlush,
    readLine,
  )
where

import Control.Exception qualified as E
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as T.IO
import System.Environment (lookupEnv)
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hPutStr, hPutStrLn, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import Wasp.Cli.Shell.Capabilities (Capabilities (..), Surroundings (..), decideCapabilities)
import Wasp.Util (checkIfOnCi)
import Wasp.Util.TextStyle qualified as TextStyle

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

getCapabilities :: Shell -> Capabilities
getCapabilities shell = shell.capabilities

writeLine :: Shell -> String -> IO ()
writeLine shell = hPutStrLn shell.output . dropStylesUnless shell.capabilities.canStyleOutput

writeErrorLine :: Shell -> String -> IO ()
writeErrorLine shell = hPutStrLn shell.errorOutput . dropStylesUnless shell.capabilities.canStyleErrorOutput

writeOutput :: Shell -> T.Text -> IO ()
writeOutput shell = writeAndFlush shell.output . dropTextStylesUnless shell.capabilities.canStyleOutput

writeErrorOutput :: Shell -> T.Text -> IO ()
writeErrorOutput shell = writeAndFlush shell.errorOutput . dropTextStylesUnless shell.capabilities.canStyleErrorOutput

-- | Unlike the other functions that write, this one keeps the text as it is,
-- whatever the output can show.
writeOutputExactly :: Shell -> T.Text -> IO ()
writeOutputExactly shell = writeAndFlush shell.output

writeAndFlush :: Handle -> T.Text -> IO ()
writeAndFlush handle text = T.IO.hPutStr handle text >> hFlush handle

-- | The call sites mark parts of their text with styles (e.g. code), whatever
-- the output is. This drops the styles when the output can't show them.
dropStylesUnless :: Bool -> String -> String
dropStylesUnless canOutputShowStyles = if canOutputShowStyles then id else TextStyle.stripStyles

dropTextStylesUnless :: Bool -> T.Text -> T.Text
dropTextStylesUnless canOutputShowStyles = if canOutputShowStyles then id else T.pack . TextStyle.stripStyles . T.unpack

isOutputATerminal :: Shell -> IO Bool
isOutputATerminal shell = hIsTerminalDevice shell.output

isErrorOutputATerminal :: Shell -> IO Bool
isErrorOutputATerminal shell = hIsTerminalDevice shell.errorOutput

-- | Thrown when the user ends an input (Ctrl+D) while a prompt is waiting for
-- an answer.
data PromptInputEnded = PromptInputEnded
  deriving (Show)

instance E.Exception PromptInputEnded

-- Explicit flush ensures prompt messages are printed immediately on all systems.
putStrFlush :: Shell -> String -> IO ()
putStrFlush shell msg = do
  hPutStr shell.output $ dropStylesUnless shell.capabilities.canStyleOutput msg
  hFlush shell.output

readLine :: Shell -> IO String
readLine shell =
  hGetLine shell.input `E.catch` \(e :: IOError) -> do
    when (isEOFError e) $ E.throwIO PromptInputEnded
    E.throwIO e
