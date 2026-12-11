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
    InteractiveTerminal,
    getInteractiveTerminal,
    getShell,
    showLiveLine,
    hideLiveLine,
    suspendLiveLine,
    resumeLiveLine,
    isOutputATerminal,
    isErrorOutputATerminal,
    PromptInputEnded (..),
    putStrFlush,
    readLine,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async)
import qualified Control.Concurrent.Async as Async
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import qualified Control.Exception as E
import Control.Monad (forever, unless, when)
import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hGetLine, hIsTerminalDevice, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import qualified Wasp.Util.TextStyle as TextStyle

-- | Everything that is written goes through its lock, so that two writers
-- never mix their output, and nothing is written over the live line.
data Shell = Shell
  { input :: Handle,
    output :: Handle,
    errorOutput :: Handle,
    stateVar :: MVar ShellState
  }

data ShellState = ShellState
  { -- | The texts of the live lines that were asked for and not hidden yet. Only
    -- the latest one is on the screen. The ones before it come back as the
    -- later ones get hidden.
    liveLineTexts :: [String],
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
  shellStateVar <-
    newMVar
      ShellState
        { liveLineTexts = [],
          spinnerFrameIndex = 0,
          spinner = Nothing,
          liveLineSuspensionsCount = 0,
          isPromptOpen = False,
          unfinishedOutputLine = "",
          unfinishedErrorOutputLine = ""
        }
  return Shell {input = inputHandle, output = outputHandle, errorOutput = errorOutputHandle, stateVar = shellStateVar}

writeLine :: Shell -> String -> IO ()
writeLine shell = writeOutput shell . T.pack . (++ "\n")

writeErrorLine :: Shell -> String -> IO ()
writeErrorLine shell = writeErrorOutput shell . T.pack . (++ "\n")

writeOutput :: Shell -> T.Text -> IO ()
writeOutput shell = write shell shell.output

writeErrorOutput :: Shell -> T.Text -> IO ()
writeErrorOutput shell = write shell shell.errorOutput

-- | While the live line is on the screen, the text goes above it.
write :: Shell -> Handle -> T.Text -> IO ()
write shell handle text = modifyState shell $ \state ->
  if isLiveLineOnScreen state
    then do
      eraseLiveLine shell
      let (completeLines, unfinishedLine) = T.breakOnEnd "\n" $ getUnfinishedLine shell handle state <> text
      writeAndFlush handle completeLines
      drawLiveLine shell state
      return $ setUnfinishedLine shell handle unfinishedLine state
    else writeAndFlush handle text >> return state

-- | Shows the text on a line that stays the last one on the screen, with a
-- spinner in front of it, until 'hideLiveLine' is called. If a live line is
-- already there, the text takes its place until then.
showLiveLine :: Shell -> String -> IO ()
showLiveLine shell text = modifyState shell $ \state -> do
  spinner <- maybe (Async.async $ turnSpinner shell) return state.spinner
  changeLiveLine shell (return ()) state state {liveLineTexts = text : state.liveLineTexts, spinner = Just spinner}

-- | Takes the latest live line off the screen. Nothing of it stays there.
hideLiveLine :: Shell -> IO ()
hideLiveLine shell = modifyState shell $ \state -> do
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
    when (isLiveLineOnScreen stateWithNextFrame) $ eraseLiveLine shell >> drawLiveLine shell stateWithNextFrame
    return stateWithNextFrame
  where
    spinnerFrameDurationInMicroseconds = 80 * 1000

-- | Takes the live line of the current state off the screen, runs the action
-- and puts the live line of the new state on the screen. If the live line is
-- gone in the new state, a line that was waiting to be completed is written
-- out first.
changeLiveLine :: Shell -> IO () -> ShellState -> ShellState -> IO ShellState
changeLiveLine shell action currentState newState = do
  when (isLiveLineOnScreen currentState) $ eraseLiveLine shell
  if isLiveLineOnScreen newState
    then action >> drawLiveLine shell newState >> return newState
    else do
      writeAndFlush shell.output newState.unfinishedOutputLine
      writeAndFlush shell.errorOutput newState.unfinishedErrorOutputLine
      action
      return newState {unfinishedOutputLine = "", unfinishedErrorOutputLine = ""}

isLiveLineOnScreen :: ShellState -> Bool
isLiveLineOnScreen state =
  not (null state.liveLineTexts) && state.liveLineSuspensionsCount == 0 && not state.isPromptOpen

drawLiveLine :: Shell -> ShellState -> IO ()
drawLiveLine shell state = case state.liveLineTexts of
  [] -> return ()
  latestText : _ -> writeAndFlush shell.output $ T.pack $ TextStyle.styleAccent spinnerFrame ++ " " ++ latestText
  where
    spinnerFrame = spinnerFrames !! state.spinnerFrameIndex

-- | Moves the cursor to the start of the line it is on and erases that line.
eraseLiveLine :: Shell -> IO ()
eraseLiveLine shell = writeAndFlush shell.output $ T.pack $ "\r" ++ TextStyle.ansiEscapeCode ++ TextStyle.ansiEraseLineCode

spinnerFrames :: [String]
spinnerFrames = ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]

getUnfinishedLine :: Shell -> Handle -> ShellState -> T.Text
getUnfinishedLine shell handle state
  | handle == shell.errorOutput = state.unfinishedErrorOutputLine
  | otherwise = state.unfinishedOutputLine

setUnfinishedLine :: Shell -> Handle -> T.Text -> ShellState -> ShellState
setUnfinishedLine shell handle unfinishedLine state
  | handle == shell.errorOutput = state {unfinishedErrorOutputLine = unfinishedLine}
  | otherwise = state {unfinishedOutputLine = unfinishedLine}

writeAndFlush :: Handle -> T.Text -> IO ()
writeAndFlush handle text = unless (T.null text) $ T.IO.hPutStr handle text >> hFlush handle

modifyState :: Shell -> (ShellState -> IO ShellState) -> IO ()
modifyState shell = modifyMVar_ shell.stateVar

newtype InteractiveTerminal = InteractiveTerminal Shell

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Shell -> IO (Maybe InteractiveTerminal)
getInteractiveTerminal shell = do
  isTerminal <- hIsTerminalDevice shell.input
  return $
    if isTerminal
      then Just $ InteractiveTerminal shell
      else Nothing

getShell :: InteractiveTerminal -> Shell
getShell (InteractiveTerminal shell) = shell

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
-- The live line is off the screen from then on until the answer is read.
putStrFlush :: Shell -> String -> IO ()
putStrFlush shell msg = modifyState shell $ \state ->
  changeLiveLine shell (writeAndFlush shell.output $ T.pack msg) state state {isPromptOpen = True}

readLine :: Shell -> IO String
readLine shell = readLineOrThrowWhenInputEnds `E.finally` closePrompt
  where
    readLineOrThrowWhenInputEnds =
      hGetLine shell.input `E.catch` \(e :: IOError) -> do
        when (isEOFError e) $ E.throwIO PromptInputEnded
        E.throwIO e

    closePrompt = modifyState shell $ \state -> changeLiveLine shell (return ()) state state {isPromptOpen = False}
