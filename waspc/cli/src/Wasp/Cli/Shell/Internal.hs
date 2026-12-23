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
import Control.Monad (foldM, forever, unless, when)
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
write shell outputStream text = updateScreen shell id [(outputStream, text)]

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
showLiveLine (LiveTerminal shell outputStream) text = do
  updateScreen shell (\state -> state {liveLineTexts = text : state.liveLineTexts, liveLineStream = outputStream}) []
  ensureSpinnerTurns
  where
    ensureSpinnerTurns = modifyState shell $ \state ->
      if null state.liveLineTexts
        then return state
        else do
          spinner <- maybe (Async.async turnSpinner) return state.spinner
          return state {spinner = Just spinner}

    turnSpinner = forever $ do
      threadDelay spinnerFrameDurationInMicroseconds
      updateScreen shell (\state -> state {spinnerFrameIndex = state.spinnerFrameIndex + 1}) []

    spinnerFrameDurationInMicroseconds = 80 * 1000

-- | Takes the latest live line off the screen. Nothing of it stays there.
hideLiveLine :: LiveTerminal -> IO ()
hideLiveLine (LiveTerminal shell _) = do
  updateScreen shell (\state -> state {liveLineTexts = drop 1 state.liveLineTexts}) []
  stopSpinnerIfNoLiveLineIsLeft
  where
    stopSpinnerIfNoLiveLineIsLeft = modifyState shell $ \state ->
      if null state.liveLineTexts
        then mapM_ Async.cancel state.spinner >> return state {spinner = Nothing}
        else return state

-- | Takes the live line off the screen until 'resumeLiveLine' is called, for
-- the time in which something else than Wasp writes to the terminal or reads
-- from it. Whatever Wasp writes in that time is written out right away.
suspendLiveLine :: LiveTerminal -> IO ()
suspendLiveLine (LiveTerminal shell _) =
  updateScreen shell (\state -> state {liveLineSuspensionsCount = state.liveLineSuspensionsCount + 1}) []

resumeLiveLine :: LiveTerminal -> IO ()
resumeLiveLine (LiveTerminal shell _) =
  updateScreen shell (\state -> state {liveLineSuspensionsCount = state.liveLineSuspensionsCount - 1}) []

-- | Changes the state and writes the texts, with the live line kept as the
-- last thing on the screen: it's taken off the screen first, and the live line
-- of the new state is put there at the end. Everything that is written to the
-- outputs is written here.
updateScreen :: Shell -> (ShellState -> ShellState) -> [(OutputStream, T.Text)] -> IO ()
updateScreen shell changeState texts = modifyState shell $ \currentState -> do
  let newState = changeState currentState
  when (isLiveLineOnScreen currentState) $ eraseLiveLine currentState
  if isLiveLineOnScreen newState
    then do
      stateAfterWriting <- foldM writeCompleteLines newState texts
      drawLiveLine stateAfterWriting
      return stateAfterWriting
    else do
      -- The live line is gone, so the lines that were waiting to be completed
      -- are written out first.
      writeAndFlush Stdout newState.unfinishedOutputLine
      writeAndFlush Stderr newState.unfinishedErrorOutputLine
      mapM_ (uncurry writeAndFlush) texts
      return newState {unfinishedOutputLine = "", unfinishedErrorOutputLine = ""}
  where
    isLiveLineOnScreen :: ShellState -> Bool
    isLiveLineOnScreen state =
      not (null state.liveLineTexts) && state.liveLineSuspensionsCount == 0 && not state.isPromptOpen

    writeCompleteLines :: ShellState -> (OutputStream, T.Text) -> IO ShellState
    writeCompleteLines state (outputStream, text) = do
      let (completeLines, unfinishedLine) = T.breakOnEnd "\n" $ getUnfinishedLine outputStream state <> text
      writeAndFlush outputStream completeLines
      return $ setUnfinishedLine outputStream unfinishedLine state

    drawLiveLine :: ShellState -> IO ()
    drawLiveLine state = case state.liveLineTexts of
      [] -> return ()
      latestText : _ -> writeAndFlush state.liveLineStream $ T.pack $ styleSpinnerFrame (spinnerFrame state) ++ " " ++ latestText

    spinnerFrame state = spinnerFrames !! (state.spinnerFrameIndex `mod` length spinnerFrames)
    spinnerFrames = ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]
    styleSpinnerFrame = TextStyle.applyStyles [TextStyle.Yellow]

    -- Moves the cursor to the start of the line it is on and erases that line.
    -- The erase code is written as it is, because dropping the styles would drop
    -- it too.
    eraseLiveLine :: ShellState -> IO ()
    eraseLiveLine state =
      writeToHandleAndFlush (getOutput shell state.liveLineStream).handle $ T.pack $ "\r" ++ TextStyle.ansiEscapeCode ++ TextStyle.ansiEraseLineCode

    getUnfinishedLine :: OutputStream -> ShellState -> T.Text
    getUnfinishedLine Stdout state = state.unfinishedOutputLine
    getUnfinishedLine Stderr state = state.unfinishedErrorOutputLine

    setUnfinishedLine :: OutputStream -> T.Text -> ShellState -> ShellState
    setUnfinishedLine Stdout unfinishedLine state = state {unfinishedOutputLine = unfinishedLine}
    setUnfinishedLine Stderr unfinishedLine state = state {unfinishedErrorOutputLine = unfinishedLine}

    writeAndFlush :: OutputStream -> T.Text -> IO ()
    writeAndFlush outputStream = writeToHandleAndFlush (getOutput shell outputStream).handle . stripUnsupportedStyles outputStream

    stripUnsupportedStyles outputStream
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
    openPrompt = updateScreen shell (\state -> state {isPromptOpen = True}) [(outputStream, T.pack text)]

    closePrompt = updateScreen shell (\state -> state {isPromptOpen = False}) []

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
