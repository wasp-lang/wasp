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
    showLiveLine,
    hideLiveLine,
    suspendLiveLine,
    resumeLiveLine,
    isStdoutATerminal,
    isPromptInputEOF,
    putStrFlush,
    readLine,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async)
import qualified Control.Concurrent.Async as Async
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (finally)
import Control.Monad (forever, unless, when)
import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hIsTerminalDevice, hSetBuffering, stderr, stdin, stdout)
import System.IO.Error (ioeGetHandle, isEOFError)
import Wasp.Util.IO.Process (OutputStream (..))
import qualified Wasp.Util.TextStyle as TextStyle

-- | Access to the Wasp process's stdin, stdout and stderr. There should only
-- be a single one, created at startup.
--
-- Everything that is written goes through its lock, so that two writers
-- never mix their output, and nothing is written over the live line.
newtype Shell = Shell (MVar ShellState)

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
    unfinishedStdoutLine :: T.Text,
    unfinishedStderrLine :: T.Text
  }

newShell :: IO Shell
newShell = do
  -- If we don't explicitly set line buffering, the output gets block-buffered
  -- when stdout is not a terminal (e.g. redirected to a file or another program),
  -- so messages from long-running commands don't show up until the command exits.
  hSetBuffering stdout LineBuffering
  Shell
    <$> newMVar
      ShellState
        { liveLineTexts = [],
          spinnerFrameIndex = 0,
          spinner = Nothing,
          liveLineSuspensionsCount = 0,
          isPromptOpen = False,
          unfinishedStdoutLine = "",
          unfinishedStderrLine = ""
        }

writeLine :: Shell -> String -> IO ()
writeLine shell = writeToStdout shell . (++ "\n")

writeToStdout :: Shell -> String -> IO ()
writeToStdout shell = write shell stdout . T.pack

writeRawOutput :: Shell -> OutputStream -> T.Text -> IO ()
writeRawOutput shell = write shell . getOutputStreamHandle

getOutputStreamHandle :: OutputStream -> Handle
getOutputStreamHandle Stdout = stdout
getOutputStreamHandle Stderr = stderr

-- | While the live line is on the screen, the text goes above it.
write :: Shell -> Handle -> T.Text -> IO ()
write shell handle text = modifyState shell $ \state ->
  if isLiveLineOnScreen state
    then do
      eraseLiveLine
      let (completeLines, unfinishedLine) = T.breakOnEnd "\n" $ getUnfinishedLine handle state <> text
      writeAndFlush handle completeLines
      drawLiveLine state
      return $ setUnfinishedLine handle unfinishedLine state
    else writeAndFlush handle text >> return state

-- | Shows the text on a line that stays the last one on the screen, with a
-- spinner in front of it, until 'hideLiveLine' is called. If a live line is
-- already there, the text takes its place until then.
showLiveLine :: Shell -> String -> IO ()
showLiveLine shell text = modifyState shell $ \state -> do
  spinner <- maybe (Async.async $ turnSpinner shell) return state.spinner
  changeLiveLine (return ()) state state {liveLineTexts = text : state.liveLineTexts, spinner = Just spinner}

-- | Takes the latest live line off the screen. Nothing of it stays there.
hideLiveLine :: Shell -> IO ()
hideLiveLine shell = modifyState shell $ \state -> do
  let remainingLiveLineTexts = drop 1 state.liveLineTexts
  when (null remainingLiveLineTexts) $ mapM_ Async.cancel state.spinner
  changeLiveLine (return ()) state $
    state
      { liveLineTexts = remainingLiveLineTexts,
        spinner = if null remainingLiveLineTexts then Nothing else state.spinner
      }

-- | Takes the live line off the screen until 'resumeLiveLine' is called, for
-- the time in which something else than Wasp writes to the terminal or reads
-- from it. Whatever Wasp writes in that time is written out right away.
suspendLiveLine :: Shell -> IO ()
suspendLiveLine shell = modifyState shell $ \state ->
  changeLiveLine (return ()) state state {liveLineSuspensionsCount = state.liveLineSuspensionsCount + 1}

resumeLiveLine :: Shell -> IO ()
resumeLiveLine shell = modifyState shell $ \state ->
  changeLiveLine (return ()) state state {liveLineSuspensionsCount = state.liveLineSuspensionsCount - 1}

turnSpinner :: Shell -> IO ()
turnSpinner shell = forever $ do
  threadDelay spinnerFrameDurationInMicroseconds
  modifyState shell $ \state -> do
    let stateWithNextFrame = state {spinnerFrameIndex = (state.spinnerFrameIndex + 1) `mod` length spinnerFrames}
    when (isLiveLineOnScreen stateWithNextFrame) $ eraseLiveLine >> drawLiveLine stateWithNextFrame
    return stateWithNextFrame
  where
    spinnerFrameDurationInMicroseconds = 80 * 1000

-- | Takes the live line of the current state off the screen, runs the action
-- and puts the live line of the new state on the screen. If the live line is
-- gone in the new state, a line that was waiting to be completed is written
-- out first.
changeLiveLine :: IO () -> ShellState -> ShellState -> IO ShellState
changeLiveLine action currentState newState = do
  when (isLiveLineOnScreen currentState) eraseLiveLine
  if isLiveLineOnScreen newState
    then action >> drawLiveLine newState >> return newState
    else do
      writeAndFlush stdout newState.unfinishedStdoutLine
      writeAndFlush stderr newState.unfinishedStderrLine
      action
      return newState {unfinishedStdoutLine = "", unfinishedStderrLine = ""}

isLiveLineOnScreen :: ShellState -> Bool
isLiveLineOnScreen state =
  not (null state.liveLineTexts) && state.liveLineSuspensionsCount == 0 && not state.isPromptOpen

drawLiveLine :: ShellState -> IO ()
drawLiveLine state = case state.liveLineTexts of
  [] -> return ()
  latestText : _ -> writeAndFlush stdout $ T.pack $ TextStyle.styleAccent spinnerFrame ++ " " ++ latestText
  where
    spinnerFrame = spinnerFrames !! state.spinnerFrameIndex

-- | Moves the cursor to the start of the line it is on and erases that line.
eraseLiveLine :: IO ()
eraseLiveLine = writeAndFlush stdout $ T.pack $ "\r" ++ TextStyle.ansiEscapeCode ++ TextStyle.ansiEraseLineCode

spinnerFrames :: [String]
spinnerFrames = ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]

getUnfinishedLine :: Handle -> ShellState -> T.Text
getUnfinishedLine handle state
  | handle == stderr = state.unfinishedStderrLine
  | otherwise = state.unfinishedStdoutLine

setUnfinishedLine :: Handle -> T.Text -> ShellState -> ShellState
setUnfinishedLine handle unfinishedLine state
  | handle == stderr = state {unfinishedStderrLine = unfinishedLine}
  | otherwise = state {unfinishedStdoutLine = unfinishedLine}

writeAndFlush :: Handle -> T.Text -> IO ()
writeAndFlush handle text = unless (T.null text) $ T.IO.hPutStr handle text >> hFlush handle

modifyState :: Shell -> (ShellState -> IO ShellState) -> IO ()
modifyState (Shell stateVar) = modifyMVar_ stateVar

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
isStdoutATerminal (Shell _) = hIsTerminalDevice stdout

-- | True for an error caused by the user ending an input (Ctrl+D) while a
-- prompt is waiting for an answer.
isPromptInputEOF :: IOError -> Bool
-- If you change the handle here, change it in `getInteractiveTerminal` too.
isPromptInputEOF e = isEOFError e && ioeGetHandle e == Just stdin

-- Explicit flush ensures prompt messages are printed immediately on all systems.
-- The live line is off the screen from then on until the answer is read.
putStrFlush :: Shell -> String -> IO ()
putStrFlush shell msg = modifyState shell $ \state ->
  changeLiveLine (writeAndFlush stdout $ T.pack msg) state state {isPromptOpen = True}

readLine :: Shell -> IO String
readLine shell = getLine `finally` closePrompt
  where
    closePrompt = modifyState shell $ \state -> changeLiveLine (return ()) state state {isPromptOpen = False}
