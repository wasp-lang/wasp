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
  ( Shell (..),
    Stream (..),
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
import Wasp.Util (checkIfOnCi)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle qualified as TextStyle

data Shell = Shell
  { input :: Stream,
    output :: Stream,
    errorOutput :: Stream,
    isOnCi :: Bool,
    isTerminalDumb :: Bool,
    isColorTurnedOff :: Bool
  }

data Stream = Stream
  { handle :: Handle,
    -- | Checked once, when the shell is created. 'Nothing' means that the
    -- check failed. Whoever asks decides what that means for them.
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
  input <- makeStream inputHandle
  output <- makeStream outputHandle
  errorOutput <- makeStream errorOutputHandle
  isOnCi <- checkIfOnCi
  isTerminalDumb <- checkIfTerminalIsDumb
  isColorTurnedOff <- checkIfColorIsTurnedOff
  return Shell {input, output, errorOutput, isOnCi, isTerminalDumb, isColorTurnedOff}
  where
    makeStream :: Handle -> IO Stream
    makeStream handle = Stream handle <$> checkIfTerminal handle

    checkIfTerminal :: Handle -> IO (Maybe Bool)
    checkIfTerminal handle = (Just <$> hIsTerminalDevice handle) `E.catch` \(_ :: IOError) -> return Nothing

    checkIfTerminalIsDumb :: IO Bool
    checkIfTerminalIsDumb = (== Just "dumb") <$> lookupEnv "TERM"

    -- https://no-color.org/: turned off when present and not an empty string.
    checkIfColorIsTurnedOff :: IO Bool
    checkIfColorIsTurnedOff = maybe False (not . null) <$> lookupEnv "NO_COLOR"

writeLine :: Shell -> OutputStream -> String -> IO ()
writeLine shell outputStream line = write shell outputStream . T.pack $ line <> "\n"

-- Explicit flush ensures prompt messages are printed immediately on all systems.
write :: Shell -> OutputStream -> T.Text -> IO ()
write shell outputStream text = T.IO.hPutStr streamHandle (stripUnsupportedStyles text) >> hFlush streamHandle
  where
    streamHandle = (getOutput shell outputStream).handle
    stripUnsupportedStyles
      | canShowStyles shell outputStream = id
      | otherwise = T.pack . TextStyle.stripStyles . T.unpack

isTerminal :: Shell -> OutputStream -> Maybe Bool
isTerminal shell outputStream = (getOutput shell outputStream).isATerminal

-- | Whether styled text (e.g. colored) written to the output is shown as
-- styled. When it isn't, the styles come out as unreadable codes.
canShowStyles :: Shell -> OutputStream -> Bool
canShowStyles shell outputStream =
  isConfirmedToBeATerminal (getOutput shell outputStream) && not shell.isTerminalDumb && not shell.isColorTurnedOff

-- | Whether a person sees what is written to the output, as it's written.
isWatched :: Shell -> OutputStream -> Bool
isWatched shell outputStream = isConfirmedToBeATerminal (getOutput shell outputStream) && not shell.isOnCi

-- When the check failed, we don't count on there being a terminal.
isConfirmedToBeATerminal :: Stream -> Bool
isConfirmedToBeATerminal stream = stream.isATerminal == Just True

getOutput :: Shell -> OutputStream -> Stream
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
  | isConfirmedToBeATerminal shell.input && isWatched shell outputStream = Just $ InteractiveTerminal shell outputStream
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
