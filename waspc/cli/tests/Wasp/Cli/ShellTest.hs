module Wasp.Cli.ShellTest where

import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (bracket)
import Control.Monad (replicateM)
import Data.List (isPrefixOf)
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hFlush, hGetChar, hGetContents', hGetLine, hPutStrLn, hSetBuffering, hSetEncoding, utf8)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell.Internal (InteractiveTerminal (..), LiveTerminal (..), PromptInputEnded (..), Shell (..), Stream (..), ask, displayLine, getInteractiveTerminal, getLiveTerminal, hideLiveLine, newStateVar, resumeLiveLine, showLiveLine, suspendLiveLine, write, writeLine, writeLineAboveLiveLine)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle (Style (Yellow), ansiEraseLineCode, ansiEscapeCode, applyStyles, styleCode)

spec_writeLine :: Spec
spec_writeLine = do
  describe "writeLine" $ do
    it "writes the text as a line" $ withNonTerminalShell $ \shell user -> do
      writeLine shell Stdout "Hello"
      user.readWrittenLine Stdout `shouldReturn` Just "Hello"

    it "flushes the line right away, regardless of the output's buffering setting" $ withNonTerminalShell $ \shell user -> do
      writeLine shell Stdout "First"
      user.readWrittenLine Stdout `shouldReturn` Just "First"
      writeLine shell Stdout "Second"
      user.readWrittenLine Stdout `shouldReturn` Just "Second"

    it "writes only to the stream it was given" $ withNonTerminalShell $ \shell user -> do
      writeLine shell Stderr "Hello"
      user.readWrittenLine Stderr `shouldReturn` Just "Hello"
      user.closeOutputAndReadTheRest Stdout `shouldReturn` ""

    it "writes a character that can't be encoded as a replacement character" $ withNonTerminalShell $ \shell user -> do
      writeLine shell Stdout $ "caf" ++ [undecodableByteStandIn] ++ ".txt"
      user.readWrittenLine Stdout `shouldReturn` Just ("caf" ++ [replacementCharacter] ++ ".txt")
  where
    -- Think of a file called "café.txt" whose name was saved in Latin-1. Its
    -- "é" is the single byte 0xE9, which isn't valid UTF-8. Haskell can't
    -- decode that byte, so it represents it as \xDCE9, a stand-in character
    -- that can't be encoded as UTF-8.
    undecodableByteStandIn = '\xDCE9'

    -- The character that stands for something that couldn't be shown (�).
    replacementCharacter = '\xFFFD'

spec_writingStyledText :: Spec
spec_writingStyledText = do
  describe "writing a styled text" $ do
    it "keeps the styles when the output is a terminal" $ withTerminalShell $ \shell user -> do
      writeLine shell Stdout styledText
      user.readWrittenLine Stdout `shouldReturn` Just styledText

    it "drops the styles when the output isn't a terminal (e.g. `wasp dev > log.txt`)" $ withTerminalShell $ \shell user -> do
      writeLine (withNonTerminalOutput shell) Stdout styledText
      user.readWrittenLine Stdout `shouldReturn` Just plainText

    it "keeps the styles on the other output when one isn't a terminal (e.g. `wasp dev > log.txt` still has them on stderr)" $ withTerminalShell $ \shell user -> do
      writeLine (withNonTerminalOutput shell) Stderr styledText
      user.readWrittenLine Stderr `shouldReturn` Just styledText

    it "drops the styles when the terminal is dumb" $ withTerminalShell $ \shell user -> do
      writeLine shell {isTerminalDumb = True} Stdout styledText
      user.readWrittenLine Stdout `shouldReturn` Just plainText

    it "drops the styles when colors are turned off" $ withTerminalShell $ \shell user -> do
      writeLine shell {isColorTurnedOff = True} Stdout styledText
      user.readWrittenLine Stdout `shouldReturn` Just plainText

    it "keeps the styles on CI" $ withTerminalShell $ \shell user -> do
      writeLine shell {isOnCi = True} Stdout styledText
      user.readWrittenLine Stdout `shouldReturn` Just styledText
  where
    styledText = "Run " ++ styleCode "wasp install"
    plainText = "Run `wasp install`"

spec_getInteractiveTerminal :: Spec
spec_getInteractiveTerminal = do
  describe "getInteractiveTerminal" $ do
    it "gives one when the input and the output are terminals" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal shell Stdout `shouldBe` Just (InteractiveTerminal shell Stdout)

    it "gives none when the input isn't a terminal (e.g. `echo y | wasp uninstall`)" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal (withNonTerminalInput shell) Stdout `shouldBe` Nothing

    it "gives none when Wasp couldn't tell whether the input is a terminal" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal (withUncheckableInput shell) Stdout `shouldBe` Nothing

    it "gives none when the output isn't a terminal (e.g. `wasp new > log.txt`)" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal (withNonTerminalOutput shell) Stdout `shouldBe` Nothing

    it "gives none on CI" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal shell {isOnCi = True} Stdout `shouldBe` Nothing

spec_getLiveTerminal :: Spec
spec_getLiveTerminal = do
  describe "getLiveTerminal" $ do
    it "gives one when the output is a terminal" $ withTerminalShell $ \shell _ -> do
      getLiveTerminal shell Stdout `shouldBe` Just (LiveTerminal shell Stdout)

    it "gives one when the input isn't a terminal (e.g. `wasp build < /dev/null`)" $ withTerminalShell $ \shell _ -> do
      getLiveTerminal (withNonTerminalInput shell) Stdout `shouldBe` Just (LiveTerminal (withNonTerminalInput shell) Stdout)

    it "gives none when the output isn't a terminal (e.g. `wasp build > log.txt`)" $ withTerminalShell $ \shell _ -> do
      getLiveTerminal (withNonTerminalOutput shell) Stdout `shouldBe` Nothing

    it "gives none on CI" $ withTerminalShell $ \shell _ -> do
      getLiveTerminal shell {isOnCi = True} Stdout `shouldBe` Nothing

    it "gives none when the terminal is dumb" $ withTerminalShell $ \shell _ -> do
      getLiveTerminal shell {isTerminalDumb = True} Stdout `shouldBe` Nothing

spec_liveLine :: Spec
spec_liveLine = do
  describe "the live line" $ do
    it "shows the text with a spinner in front of it, without ending the line" $ withLiveTerminal $ \terminal user -> do
      showLiveLine terminal "Building the SDK"
      user.readWrittenText Stdout (length firstLiveLine) `shouldReturn` Just firstLiveLine
      hideLiveLine terminal

    it "is erased when it's hidden" $ withLiveTerminal $ \terminal user -> do
      showLiveLine terminal "Building the SDK"
      hideLiveLine terminal
      written <- user.closeOutputAndReadTheRest Stdout
      written `shouldStartWith` firstLiveLine
      written `shouldEndWith` eraseLine

    it "stays below a line that is written while it's shown" $ withLiveTerminal $ \terminal user -> do
      showLiveLine terminal "Building the SDK"
      writeLineAboveLiveLine terminal "Installed 3 packages"
      hideLiveLine terminal
      written <- user.closeOutputAndReadTheRest Stdout
      written `shouldContain` (eraseLine ++ "Installed 3 packages\n")
      afterTheFirst (eraseLine ++ "Installed 3 packages\n") written `shouldContain` " Building the SDK"

    it "holds back a line that isn't complete yet, since the live line needs a row of its own" $ withLiveTerminal $ \terminal@(LiveTerminal shell _) user -> do
      showLiveLine terminal "Building the SDK"
      write shell Stdout "Installed "
      write shell Stdout "3 packages\n"
      hideLiveLine terminal
      written <- user.closeOutputAndReadTheRest Stdout
      written `shouldContain` (eraseLine ++ "Installed 3 packages\n")

    it "writes out a line that is still incomplete when it's hidden" $ withLiveTerminal $ \terminal@(LiveTerminal shell _) user -> do
      showLiveLine terminal "Building the SDK"
      write shell Stdout "Installed "
      hideLiveLine terminal
      user.closeOutputAndReadTheRest Stdout >>= (`shouldEndWith` (eraseLine ++ "Installed "))

    it "gives its place to a newer one and takes it back when that one is hidden" $ withLiveTerminal $ \terminal user -> do
      showLiveLine terminal "Compiling the project"
      showLiveLine terminal "Building the SDK"
      hideLiveLine terminal
      hideLiveLine terminal
      written <- user.closeOutputAndReadTheRest Stdout
      afterTheFirst " Building the SDK" written `shouldContain` " Compiling the project"
      written `shouldEndWith` eraseLine

    it "is off the screen while it's suspended, and what is written then goes out right away" $ withLiveTerminal $ \terminal@(LiveTerminal shell _) user -> do
      showLiveLine terminal "Migrating the database"
      suspendLiveLine shell
      write shell Stdout "Enter a name: "
      user.closeOutputAndReadTheRest Stdout >>= (`shouldEndWith` (eraseLine ++ "Enter a name: "))

    it "comes back when it's resumed" $ withLiveTerminal $ \terminal@(LiveTerminal shell _) user -> do
      showLiveLine terminal "Migrating the database"
      suspendLiveLine shell
      resumeLiveLine shell
      hideLiveLine terminal
      written <- user.closeOutputAndReadTheRest Stdout
      afterTheFirst eraseLine written `shouldContain` " Migrating the database"
  where
    firstLiveLine = applyStyles [Yellow] "⠋" ++ " Building the SDK"

    eraseLine = "\r" ++ ansiEscapeCode ++ ansiEraseLineCode

    afterTheFirst :: String -> String -> String
    afterTheFirst part text = case breakOnPart text of
      Just rest -> rest
      Nothing -> ""
      where
        breakOnPart remaining
          | part `isPrefixOf` remaining = Just $ drop (length part) remaining
          | null remaining = Nothing
          | otherwise = breakOnPart $ drop 1 remaining

spec_displayLine :: Spec
spec_displayLine = do
  describe "displayLine" $ do
    it "shows the line" $ withInteractiveTerminal $ \terminal user -> do
      displayLine terminal "Choose a starter template"
      user.readWrittenLine Stdout `shouldReturn` Just "Choose a starter template"

spec_ask :: Spec
spec_ask = do
  describe "ask" $ do
    it "shows the text and gives back what the person typed" $ withInteractiveTerminal $ \terminal user -> do
      let question = "Enter the project name: " :: String
      withAsync (ask terminal question) $ \answer -> do
        -- The person has to see the question before they can answer it.
        user.readWrittenText Stdout (length question) `shouldReturn` Just question
        user.typeLine "my-app"
        wait answer `shouldReturn` "my-app"
        -- Wasp must print nothing after the question, not even a line break.
        -- A line break would move the person's answer to the next line.
        user.closeOutputAndReadTheRest Stdout `shouldReturn` ""

    it "throws PromptInputEnded when the input ends (Ctrl+D)" $ withInteractiveTerminal $ \terminal user -> do
      user.endInput
      ask terminal "Enter the project name: " `shouldThrow` (\PromptInputEnded -> True)

-- | Whoever is at a test shell: they type into its input and read its output.
data ShellUser = ShellUser
  { typeLine :: String -> IO (),
    endInput :: IO (),
    -- | Reads the next line that the shell wrote to the given output. Gives
    -- 'Nothing' if no line arrives within a second.
    readWrittenLine :: OutputStream -> IO (Maybe String),
    -- | Like 'readWrittenLine', for a text of the given length that doesn't
    -- end its line (e.g. a question that waits for its answer).
    readWrittenText :: OutputStream -> Int -> IO (Maybe String),
    -- | Closes the shell's end of the given output and reads everything left
    -- in it. Use it to check that the shell wrote nothing more.
    --
    -- Waiting a second for nothing to arrive would also work, but it's slow,
    -- it misses text the shell wrote without flushing, and on Windows the wait
    -- never ends. Closing has none of these problems.
    --
    -- It closes the output, so call it last.
    closeOutputAndReadTheRest :: OutputStream -> IO String
  }

-- | Runs a test with a shell whose streams are pipes.
withNonTerminalShell :: (Shell -> ShellUser -> IO a) -> IO a
withNonTerminalShell test =
  withPipe $ \(input, typedInput) ->
    withPipe $ \(writtenOutput, output) ->
      withPipe $ \(writtenErrorOutput, errorOutput) -> do
        mapM_ (`hSetEncoding` utf8) [input, typedInput, writtenOutput, output, writtenErrorOutput, errorOutput]
        -- The tests check that the shell flushes what it writes, and only block
        -- buffering shows that: a short text then stays in memory until it's
        -- flushed, so a line the shell didn't flush never reaches the reader.
        -- With any other buffering the line would arrive anyway, and the tests
        -- would pass even if the shell never flushed.
        --
        -- A pipe is block-buffered by default. We set it anyway so that the
        -- tests don't depend on a default.
        mapM_ (`hSetBuffering` BlockBuffering Nothing) [output, errorOutput]
        let getWritten outputStream = case outputStream of
              Stdout -> writtenOutput
              Stderr -> writtenErrorOutput
            getShellEnd outputStream = case outputStream of
              Stdout -> output
              Stderr -> errorOutput
        stateVar <- newStateVar
        test
          Shell
            { input = Stream input (Just False),
              output = Stream output (Just False),
              errorOutput = Stream errorOutput (Just False),
              isOnCi = False,
              isTerminalDumb = False,
              isColorTurnedOff = False,
              stateVar
            }
          ShellUser
            { typeLine = \line -> hPutStrLn typedInput line >> hFlush typedInput,
              endInput = hClose typedInput,
              readWrittenLine = readLineOrGiveUp . getWritten,
              readWrittenText = readTextOrGiveUp . getWritten,
              closeOutputAndReadTheRest = \outputStream -> hClose (getShellEnd outputStream) >> hGetContents' (getWritten outputStream)
            }

-- | Like 'withNonTerminalShell', with a shell that takes all its streams to be terminals.
-- The streams are still pipes. The shell never checks them itself, it only
-- reads their 'isATerminal'.
withTerminalShell :: (Shell -> ShellUser -> IO a) -> IO a
withTerminalShell test = withNonTerminalShell $ \shell -> test (withAllStreamsAsTerminals shell)
  where
    withAllStreamsAsTerminals shell =
      shell
        { input = asTerminal shell.input,
          output = asTerminal shell.output,
          errorOutput = asTerminal shell.errorOutput
        }

    asTerminal stream = stream {isATerminal = Just True}

withNonTerminalInput :: Shell -> Shell
withNonTerminalInput shell = shell {input = shell.input {isATerminal = Just False}}

withUncheckableInput :: Shell -> Shell
withUncheckableInput shell = shell {input = shell.input {isATerminal = Nothing}}

withNonTerminalOutput :: Shell -> Shell
withNonTerminalOutput shell = shell {output = shell.output {isATerminal = Just False}}

withLiveTerminal :: (LiveTerminal -> ShellUser -> Expectation) -> Expectation
withLiveTerminal test =
  withTerminalShell $ \shell user ->
    case getLiveTerminal shell Stdout of
      Nothing -> expectationFailure "Expected to get a live terminal"
      Just terminal -> test terminal user

withInteractiveTerminal :: (InteractiveTerminal -> ShellUser -> Expectation) -> Expectation
withInteractiveTerminal test =
  withTerminalShell $ \shell user ->
    case getInteractiveTerminal shell Stdout of
      Nothing -> expectationFailure "Expected to get an interactive terminal"
      Just terminal -> test terminal user

-- | Reading waits until a line arrives, so a line that never comes (e.g.
-- because the shell didn't flush it) would make a test wait forever. This
-- gives up after a second instead, so that the test can fail.
readLineOrGiveUp :: Handle -> IO (Maybe String)
readLineOrGiveUp handle = giveUpAfterASecond $ hGetLine handle

readTextOrGiveUp :: Handle -> Int -> IO (Maybe String)
readTextOrGiveUp handle textLength = giveUpAfterASecond $ replicateM textLength (hGetChar handle)

giveUpAfterASecond :: IO a -> IO (Maybe a)
giveUpAfterASecond = timeout oneSecondInMicroseconds
  where
    oneSecondInMicroseconds = 1_000_000

withPipe :: ((Handle, Handle) -> IO a) -> IO a
withPipe = bracket createPipe closeBothEnds
  where
    -- The write end goes first: closing it flushes what is still buffered,
    -- which fails once nobody can read it.
    closeBothEnds (readEnd, writeEnd) = hClose writeEnd >> hClose readEnd
