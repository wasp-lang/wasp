module Wasp.Cli.ShellTest where

import Control.Exception (bracket)
import Data.Maybe (isJust)
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hFlush, hGetLine, hPutStrLn, hSetBuffering, hSetEncoding, utf8)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell.Internal (InteractiveTerminal, PromptInputEnded (..), Shell (..), Stream (..), ask, displayLine, getInteractiveTerminal, newShellWith, writeLine)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle (styleCode)

spec_writeLine :: Spec
spec_writeLine = do
  it "writes the text as a line" $ withShell $ \shell readWrittenLine -> do
    writeLine shell Stderr "Hello"
    readWrittenLine `shouldReturn` Just "Hello"

  it "flushes the line right away, regardless of the output's buffering setting" $ withShell $ \shell readWrittenLine -> do
    writeLine shell Stderr "First"
    readWrittenLine `shouldReturn` Just "First"
    writeLine shell Stderr "Second"
    readWrittenLine `shouldReturn` Just "Second"

  it "writes a character that can't be encoded as a replacement character" $ withShell $ \shell readWrittenLine -> do
    writeLine shell Stderr $ "caf" ++ [undecodableByteStandIn] ++ ".txt"
    readWrittenLine `shouldReturn` Just ("caf" ++ [replacementCharacter] ++ ".txt")

  it "writes nothing when building the text fails partway" $ withShell $ \shell readWrittenLine -> do
    writeLine shell Stderr ("Written before the failure" ++ error "Failed to build the text")
      `shouldThrow` errorCall "Failed to build the text"
    writeLine shell Stderr "Written after the failure"
    readWrittenLine `shouldReturn` Just "Written after the failure"
  where
    -- Think of a file called "café.txt" whose name was saved in Latin-1. Its
    -- "é" is the single byte 0xE9, which isn't valid UTF-8. Haskell can't
    -- decode that byte, so it keeps it as this stand-in character, and the
    -- stand-in can't be encoded as UTF-8.
    undecodableByteStandIn = '\xDCE9'

    -- The character that stands for something that couldn't be shown (�).
    replacementCharacter = '\xFFFD'

spec_writingStyledText :: Spec
spec_writingStyledText = do
  describe "writing a styled text" $ do
    it "keeps the styles when the output is a terminal" $ withTerminalShell $ \shell ends -> do
      writeLine shell Stdout styledText
      ends.readWrittenLine `shouldReturn` Just styledText

    it "drops the styles when the output isn't a terminal (e.g. `wasp dev > log.txt`)" $ withTerminalShell $ \shell ends -> do
      writeLine (withNonTerminalOutput shell) Stdout styledText
      ends.readWrittenLine `shouldReturn` Just plainText

    it "drops the styles when the terminal is dumb" $ withTerminalShell $ \shell ends -> do
      writeLine shell {isTerminalDumb = True} Stdout styledText
      ends.readWrittenLine `shouldReturn` Just plainText

    it "drops the styles when colors are turned off" $ withTerminalShell $ \shell ends -> do
      writeLine shell {isColorTurnedOff = True} Stdout styledText
      ends.readWrittenLine `shouldReturn` Just plainText

    it "keeps the styles on CI" $ withTerminalShell $ \shell ends -> do
      writeLine shell {isOnCi = True} Stdout styledText
      ends.readWrittenLine `shouldReturn` Just styledText
  where
    styledText = "Run " ++ styleCode "wasp install"
    plainText = "Run wasp install"

spec_getInteractiveTerminal :: Spec
spec_getInteractiveTerminal = do
  describe "getInteractiveTerminal" $ do
    it "gives one when the input and the output are terminals" $ withTerminalShell $ \shell _ -> do
      canGetInteractiveTerminal shell `shouldBe` True

    it "gives none when the input isn't a terminal (e.g. `echo y | wasp uninstall`)" $ withTerminalShell $ \shell _ -> do
      canGetInteractiveTerminal (withNonTerminalInput shell) `shouldBe` False

    it "gives none when the output isn't a terminal (e.g. `wasp new > log.txt`)" $ withTerminalShell $ \shell _ -> do
      canGetInteractiveTerminal (withNonTerminalOutput shell) `shouldBe` False

    it "gives none on CI" $ withTerminalShell $ \shell _ -> do
      canGetInteractiveTerminal shell {isOnCi = True} `shouldBe` False
  where
    canGetInteractiveTerminal shell = isJust $ getInteractiveTerminal shell Stdout

spec_displayLine :: Spec
spec_displayLine = do
  describe "displayLine" $ do
    it "shows the line" $ withInteractiveTerminal $ \terminal ends -> do
      displayLine terminal "Choose a starter template"
      ends.readWrittenLine `shouldReturn` Just "Choose a starter template"

spec_ask :: Spec
spec_ask = do
  describe "ask" $ do
    it "shows the text and gives back what the person typed" $ withInteractiveTerminal $ \terminal ends -> do
      ends.typeLine "my-app"
      ask terminal "Enter the project name: " `shouldReturn` "my-app"
      -- The text has no line end of its own, so we end the line to read it.
      displayLine terminal ""
      ends.readWrittenLine `shouldReturn` Just "Enter the project name: "

    it "throws PromptInputEnded when the input ends (Ctrl+D)" $ withInteractiveTerminal $ \terminal ends -> do
      ends.endInput
      ask terminal "Enter the project name: " `shouldThrow` (\PromptInputEnded -> True)

-- | The other ends of a test shell's input and output.
data ShellEnds = ShellEnds
  { -- | Types a line into the shell's input, as a person would.
    typeLine :: String -> IO (),
    endInput :: IO (),
    -- | Reads the next line that the shell wrote to its output. Gives
    -- 'Nothing' if no line arrives within a second.
    readWrittenLine :: IO (Maybe String)
  }

-- | Runs a test with a shell that takes itself to be in a normal terminal.
--
-- The streams are really pipes. The shell only goes by what it is told here.
withTerminalShell :: (Shell -> ShellEnds -> IO a) -> IO a
withTerminalShell test =
  withPipe $ \(input, typedInput) ->
    withPipe $ \(writtenOutput, output) -> do
      mapM_ (`hSetEncoding` utf8) [input, typedInput, writtenOutput, output]
      test
        Shell
          { input = Stream input (Just True),
            output = Stream output (Just True),
            errorOutput = Stream output (Just True),
            isOnCi = False,
            isTerminalDumb = False,
            isColorTurnedOff = False
          }
        ShellEnds
          { typeLine = \line -> hPutStrLn typedInput line >> hFlush typedInput,
            endInput = hClose typedInput,
            readWrittenLine = readLineOrGiveUp writtenOutput
          }

withInteractiveTerminal :: (InteractiveTerminal -> ShellEnds -> Expectation) -> Expectation
withInteractiveTerminal test =
  withTerminalShell $ \shell ends ->
    case getInteractiveTerminal shell Stdout of
      Nothing -> expectationFailure "Expected to get an interactive terminal"
      Just terminal -> test terminal ends

withNonTerminalInput :: Shell -> Shell
withNonTerminalInput shell = shell {input = (input shell) {isATerminal = Just False}}

withNonTerminalOutput :: Shell -> Shell
withNonTerminalOutput shell = shell {output = (output shell) {isATerminal = Just False}}

-- | Runs a test with a shell and a way to read the next line that the shell
-- wrote to its error output. Reading gives 'Nothing' if no line arrives within
-- a second.
withShell :: (Shell -> IO (Maybe String) -> IO a) -> IO a
withShell test =
  -- A shell needs an input and an output too. The tests don't use them.
  withPipe $ \(_input, _output) ->
    withPipe $ \(writtenErrorOutput, errorOutput) -> do
      hSetEncoding errorOutput utf8
      hSetEncoding writtenErrorOutput utf8
      -- The tests check that the shell flushes what it writes, and only block
      -- buffering shows that: a short text then stays in memory until it's
      -- flushed, so a line the shell didn't flush never reaches the reader.
      -- With any other buffering the line would arrive anyway, and the tests
      -- would pass even if the shell never flushed.
      --
      -- A pipe is block-buffered by default. We set it anyway so that the
      -- tests don't depend on a default. We use the shell's error output
      -- because the shell makes its output line-buffered when it's created.
      hSetBuffering errorOutput (BlockBuffering Nothing)
      shell <- newShellWith _input _output errorOutput
      test shell (readLineOrGiveUp writtenErrorOutput)

-- | Reading waits until a line arrives, so a line that never comes (e.g.
-- because the shell didn't flush it) would make a test wait forever. This
-- gives up after a second instead, so that the test can fail.
readLineOrGiveUp :: Handle -> IO (Maybe String)
readLineOrGiveUp handle = timeout oneSecondInMicroseconds $ hGetLine handle
  where
    oneSecondInMicroseconds = 1000000

withPipe :: ((Handle, Handle) -> IO a) -> IO a
withPipe = bracket createPipe closeBothEnds
  where
    -- The write end goes first: closing it flushes what is still buffered,
    -- which fails once nobody can read it.
    closeBothEnds (readEnd, writeEnd) = hClose writeEnd >> hClose readEnd
