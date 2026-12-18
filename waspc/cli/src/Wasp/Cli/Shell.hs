{-# LANGUAGE DuplicateRecordFields #-}

-- | The only module that works with stdout, stdin and stderr. Everything Wasp
-- writes to them or reads from them goes through here.
--
-- It also knows what each of them can do (e.g. whether an output shows text
-- styles) and behaves accordingly, so that no other module has to check.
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
import System.Environment (lookupEnv)
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import Wasp.Cli.Shell.Capabilities (Surroundings (..), doesOutputShowStyles, isOutputWatched)
import Wasp.Util (checkIfOnCi)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle qualified as TextStyle

data Shell = Shell
  { input :: Input,
    output :: Output,
    errorOutput :: Output
  }

-- | The place a shell reads from.
data Input = Input
  { handle :: Handle,
    -- | Checked once, when the shell is created. 'Nothing' means that the
    -- check failed. Whoever asks decides what that means for them.
    isATerminal :: Maybe Bool
  }

-- | One of the two places a shell writes to.
data Output = Output
  { handle :: Handle,
    -- | Checked once and with the same meaning as for the 'Input'.
    isATerminal :: Maybe Bool,
    -- | Whether a person sees what is written to it, as it's written.
    isWatched :: Bool,
    -- | Whether it shows text styles (e.g. colours).
    showsStyles :: Bool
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
  input <- Input inputHandle <$> checkIfTerminal inputHandle
  output <- makeOutput outputHandle
  errorOutput <- makeOutput errorOutputHandle
  return Shell {input, output, errorOutput}
  where
    makeOutput :: Handle -> IO Output
    makeOutput handle = do
      isATerminal <- checkIfTerminal handle
      surroundings <- getSurroundings isATerminal
      return
        Output
          { handle,
            isATerminal,
            isWatched = isOutputWatched surroundings,
            showsStyles = doesOutputShowStyles surroundings
          }

    checkIfTerminal :: Handle -> IO (Maybe Bool)
    checkIfTerminal handle = (Just <$> hIsTerminalDevice handle) `E.catch` \(_ :: IOError) -> return Nothing

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Maybe Bool -> IO Surroundings
getSurroundings isOutputKnownAsTerminal = do
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return
    Surroundings
      { -- When the check failed, we don't count on there being a terminal.
        isOutputTerminal = isOutputKnownAsTerminal == Just True,
        isOnCi,
        terminalType,
        noColor
      }

writeLine :: Shell -> OutputStream -> String -> IO ()
writeLine shell outputStream line = write shell outputStream . T.pack $ line <> "\n"

-- Explicit flush ensures prompt messages are printed immediately on all systems.
write :: Shell -> OutputStream -> T.Text -> IO ()
write shell outputStream text = T.IO.hPutStr output.handle (dropStylesThatAreNotShown text) >> hFlush output.handle
  where
    dropStylesThatAreNotShown = if output.showsStyles then id else T.pack . TextStyle.stripStyles . T.unpack
    output = getOutput shell outputStream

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
  -- A question written into a file or a CI log is a question nobody sees.
  | shell.input.isATerminal == Just True && (getOutput shell outputStream).isWatched = Just $ InteractiveTerminal shell outputStream
  | otherwise = Nothing

displayLine :: InteractiveTerminal -> String -> IO ()
displayLine (InteractiveTerminal shell outputStream) = writeLine shell outputStream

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
  hGetLine shell.input.handle `E.catch` \(e :: IOError) -> do
    when (isEOFError e) $ E.throwIO PromptInputEnded
    E.throwIO e
