-- | The implementation of "Wasp.Cli.Shell". It's a module of its own so that the
-- tests can reach all of it. Everything else imports "Wasp.Cli.Shell".
module Wasp.Cli.Shell.Internal
  ( Shell (..),
    Stream (..),
    StateVar,
    newStateVar,
    newStdShell,
    newShellWith,
    writeLine,
    write,
    isTerminal,
    InteractiveTerminal (..),
    getInteractiveTerminal,
    displayLine,
    ask,
    LiveTerminal (..),
    getLiveTerminal,
    writeLineAboveLiveLine,
    showLiveLine,
    hideLiveLine,
    suspendLiveLine,
    resumeLiveLine,
    PromptInputEnded (..),
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception qualified as E
import Control.Monad (forever, unless, when)
import Data.Text qualified as T
import Data.Text.IO qualified as T.IO
import System.Environment (lookupEnv)
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import Wasp.Util (checkIfOnCi)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle qualified as TextStyle

-- | Everything that is written goes through its lock, so that two writers
-- never mix their output, and nothing is written over the live line.
data Shell = Shell
  { input :: Stream,
    output :: Stream,
    errorOutput :: Stream,
    isOnCi :: Bool,
    isTerminalDumb :: Bool,
    isColorTurnedOff :: Bool,
    stateVar :: StateVar
  }
  deriving (Eq, Show)

data Stream = Stream
  { handle :: Handle,
    -- | Checked once, when the shell is created. 'Nothing' means that the
    -- check failed. Whoever asks decides what that means for them.
    isATerminal :: Maybe Bool
  }
  deriving (Eq, Show)

-- | What changes while Wasp runs. Two shells are the same only if they share it.
newtype StateVar = StateVar (MVar ShellState)
  deriving (Eq)

instance Show StateVar where
  show _ = "StateVar"

data ShellState = ShellState
  { -- | The texts of the live lines that were asked for and not hidden yet. Only
    -- the latest one is on the screen. The ones before it come back as the
    -- later ones get hidden.
    liveLineTexts :: [String],
    -- | The output that the latest live line is on.
    liveLineStream :: OutputStream,
    spinnerFrameIndex :: Int,
    -- | Redraws the live line to make its spinner turn. Runs for as long as
    -- there is a live line.
    spinner :: Maybe (Async ()),
    -- | See 'suspendLiveLine'.
    liveLineSuspensionsCount :: Int,
    isPromptOpen :: Bool,
    -- | While the live line is on the screen, a line is written out only
    -- once it's complete, because the live line needs a row of its own. These
    -- are the unfinished ends of what was written so far.
    unfinishedOutputLine :: T.Text,
    unfinishedErrorOutputLine :: T.Text
  }

newStateVar :: IO StateVar
newStateVar =
  StateVar
    <$> newMVar
      ShellState
        { liveLineTexts = [],
          liveLineStream = Stdout,
          spinnerFrameIndex = 0,
          spinner = Nothing,
          liveLineSuspensionsCount = 0,
          isPromptOpen = False,
          unfinishedOutputLine = "",
          unfinishedErrorOutputLine = ""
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
  stateVar <- newStateVar
  return Shell {input, output, errorOutput, isOnCi, isTerminalDumb, isColorTurnedOff, stateVar}
  where
    makeStream :: Handle -> IO Stream
    makeStream handle = Stream handle <$> checkIfTerminal handle

    checkIfTerminal :: Handle -> IO (Maybe Bool)
    checkIfTerminal handle = (Just <$> hIsTerminalDevice handle) `E.catch` \(_ :: IOError) -> return Nothing

    checkIfTerminalIsDumb :: IO Bool
    checkIfTerminalIsDumb = (== Just "dumb") <$> lookupEnv "TERM"

    -- https://no-color.org/: turned off when present and not an empty string.
    -- The standard is only about colors. We turn off all styles (e.g. bold),
    -- see https://github.com/wasp-lang/wasp/issues/5798.
    checkIfColorIsTurnedOff :: IO Bool
    checkIfColorIsTurnedOff = maybe False (not . null) <$> lookupEnv "NO_COLOR"

writeLine :: Shell -> OutputStream -> String -> IO ()
writeLine shell outputStream line = write shell outputStream . T.pack $ line <> "\n"

-- | While the live line is on the screen, the text goes above it.
write :: Shell -> OutputStream -> T.Text -> IO ()
write shell outputStream text = modifyState shell $ \state ->
  if isLiveLineOnScreen state
    then do
      eraseLiveLine shell state
      let (completeLines, unfinishedLine) = T.breakOnEnd "\n" $ getUnfinishedLine outputStream state <> text
      writeAndFlush shell outputStream completeLines
      drawLiveLine shell state
      return $ setUnfinishedLine outputStream unfinishedLine state
    else writeAndFlush shell outputStream text >> return state

-- | A shell whose output a person watches, on a terminal that can move the
-- cursor back. Wasp can keep a line there that it redraws as things change
-- (e.g. a spinner).
data LiveTerminal = LiveTerminal Shell OutputStream
  deriving (Eq, Show)

-- This is the only way to get a live terminal.
-- The caller can decide what to do if they can't get one, e.g. write a line
-- that stays for each step.
getLiveTerminal :: Shell -> OutputStream -> Maybe LiveTerminal
getLiveTerminal shell outputStream
  | isWatched shell outputStream && not shell.isTerminalDumb = Just $ LiveTerminal shell outputStream
  | otherwise = Nothing

writeLineAboveLiveLine :: LiveTerminal -> String -> IO ()
writeLineAboveLiveLine (LiveTerminal shell outputStream) = writeLine shell outputStream

-- | Shows the text on a line that stays the last one on the screen, with a
-- spinner in front of it, until 'hideLiveLine' is called. If a live line is
-- already there, the text takes its place until then.
showLiveLine :: LiveTerminal -> String -> IO ()
showLiveLine (LiveTerminal shell outputStream) text = modifyState shell $ \state -> do
  spinner <- maybe (Async.async $ turnSpinner shell) return state.spinner
  changeLiveLine shell (return ()) state state {liveLineTexts = text : state.liveLineTexts, liveLineStream = outputStream, spinner = Just spinner}

-- | Takes the latest live line off the screen. Nothing of it stays there.
hideLiveLine :: LiveTerminal -> IO ()
hideLiveLine (LiveTerminal shell _) = modifyState shell $ \state -> do
  let remainingLiveLineTexts = drop 1 state.liveLineTexts
  when (null remainingLiveLineTexts) $ mapM_ Async.cancel state.spinner
  changeLiveLine shell (return ()) state $
    state
      { liveLineTexts = remainingLiveLineTexts,
        spinner = if null remainingLiveLineTexts then Nothing else state.spinner
      }

-- | Takes the live line off the screen until 'resumeLiveLine' is called, for
-- the time in which something else than Wasp writes to the terminal or reads
-- from it. Whatever Wasp writes in that time is written out right away.
suspendLiveLine :: Shell -> IO ()
suspendLiveLine shell = modifyState shell $ \state ->
  changeLiveLine shell (return ()) state state {liveLineSuspensionsCount = state.liveLineSuspensionsCount + 1}

resumeLiveLine :: Shell -> IO ()
resumeLiveLine shell = modifyState shell $ \state ->
  changeLiveLine shell (return ()) state state {liveLineSuspensionsCount = state.liveLineSuspensionsCount - 1}

turnSpinner :: Shell -> IO ()
turnSpinner shell = forever $ do
  threadDelay spinnerFrameDurationInMicroseconds
  modifyState shell $ \state -> do
    let stateWithNextFrame = state {spinnerFrameIndex = (state.spinnerFrameIndex + 1) `mod` length spinnerFrames}
    when (isLiveLineOnScreen stateWithNextFrame) $ eraseLiveLine shell stateWithNextFrame >> drawLiveLine shell stateWithNextFrame
    return stateWithNextFrame
  where
    spinnerFrameDurationInMicroseconds = 80 * 1000

-- | Takes the live line of the current state off the screen, runs the action
-- and puts the live line of the new state on the screen. If the live line is
-- gone in the new state, a line that was waiting to be completed is written
-- out first.
changeLiveLine :: Shell -> IO () -> ShellState -> ShellState -> IO ShellState
changeLiveLine shell action currentState newState = do
  when (isLiveLineOnScreen currentState) $ eraseLiveLine shell currentState
  if isLiveLineOnScreen newState
    then action >> drawLiveLine shell newState >> return newState
    else do
      writeAndFlush shell Stdout newState.unfinishedOutputLine
      writeAndFlush shell Stderr newState.unfinishedErrorOutputLine
      action
      return newState {unfinishedOutputLine = "", unfinishedErrorOutputLine = ""}

isLiveLineOnScreen :: ShellState -> Bool
isLiveLineOnScreen state =
  not (null state.liveLineTexts) && state.liveLineSuspensionsCount == 0 && not state.isPromptOpen

drawLiveLine :: Shell -> ShellState -> IO ()
drawLiveLine shell state = case state.liveLineTexts of
  [] -> return ()
  latestText : _ -> writeAndFlush shell state.liveLineStream $ T.pack $ styleSpinnerFrame spinnerFrame ++ " " ++ latestText
  where
    spinnerFrame = spinnerFrames !! state.spinnerFrameIndex
    styleSpinnerFrame = TextStyle.applyStyles [TextStyle.Yellow]

-- | Moves the cursor to the start of the line it is on and erases that line.
-- The erase code is written as it is, because dropping the styles would drop
-- it too.
eraseLiveLine :: Shell -> ShellState -> IO ()
eraseLiveLine shell state =
  writeToHandleAndFlush (getOutput shell state.liveLineStream).handle $ T.pack $ "\r" ++ TextStyle.ansiEscapeCode ++ TextStyle.ansiEraseLineCode

spinnerFrames :: [String]
spinnerFrames = ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]

getUnfinishedLine :: OutputStream -> ShellState -> T.Text
getUnfinishedLine Stdout state = state.unfinishedOutputLine
getUnfinishedLine Stderr state = state.unfinishedErrorOutputLine

setUnfinishedLine :: OutputStream -> T.Text -> ShellState -> ShellState
setUnfinishedLine Stdout unfinishedLine state = state {unfinishedOutputLine = unfinishedLine}
setUnfinishedLine Stderr unfinishedLine state = state {unfinishedErrorOutputLine = unfinishedLine}

writeAndFlush :: Shell -> OutputStream -> T.Text -> IO ()
writeAndFlush shell outputStream = writeToHandleAndFlush (getOutput shell outputStream).handle . stripUnsupportedStyles
  where
    stripUnsupportedStyles
      | canShowStyles shell outputStream = id
      | otherwise = T.pack . TextStyle.stripStyles . T.unpack

-- Explicit flush ensures prompt messages are printed immediately on all systems.
writeToHandleAndFlush :: Handle -> T.Text -> IO ()
writeToHandleAndFlush handle text = unless (T.null text) $ T.IO.hPutStr handle text >> hFlush handle

modifyState :: Shell -> (ShellState -> IO ShellState) -> IO ()
modifyState Shell {stateVar = StateVar stateVar} = modifyMVar_ stateVar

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

-- When we couldn't check whether the stream is a terminal, we don't count on it
-- being one.
isConfirmedToBeATerminal :: Stream -> Bool
isConfirmedToBeATerminal stream = stream.isATerminal == Just True

getOutput :: Shell -> OutputStream -> Stream
getOutput shell Stdout = shell.output
getOutput shell Stderr = shell.errorOutput

-- | A shell with a person at it. We can show them something and ask them for
-- an answer, on the output it was made for.
data InteractiveTerminal = InteractiveTerminal Shell OutputStream
  deriving (Eq, Show)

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
  openPrompt
  readLine shell `E.finally` closePrompt
  where
    -- The live line is off the screen from then on until the answer is read.
    openPrompt = modifyState shell $ \state ->
      changeLiveLine shell (writeAndFlush shell outputStream $ T.pack text) state state {isPromptOpen = True}

    closePrompt = modifyState shell $ \state -> changeLiveLine shell (return ()) state state {isPromptOpen = False}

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
