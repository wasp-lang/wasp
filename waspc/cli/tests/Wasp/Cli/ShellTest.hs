module Wasp.Cli.ShellTest where

import Control.Exception (bracket)
import Data.Maybe (isJust, isNothing)
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hFlush, hGetLine, hPutStrLn, hSetBuffering, hSetEncoding, utf8)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell (InteractiveTerminal, PromptInputEnded (..), Shell, Surroundings (..), ask, displayLine, getInteractiveTerminal, makeShell, newShellWith, writeLine)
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
    it "keeps the styles when the output is a terminal" $ withShellIn aTerminal $ \shell ends -> do
      shouldWriteStyledTo shell ends Stdout
      shouldWriteStyledTo shell ends Stderr

    it "drops the styles when the output isn't a terminal (e.g. `wasp dev > log.txt`)" $ do
      withShellIn aTerminal {isOutputTerminal = Just False} $ \shell ends ->
        shouldWritePlainTo shell ends Stdout

    it "decides for each output on its own (e.g. `wasp dev 2> errors.txt`)" $ do
      withShellIn aTerminal {isErrorOutputTerminal = Just False} $ \shell ends -> do
        shouldWriteStyledTo shell ends Stdout
        shouldWritePlainTo shell ends Stderr

    it "drops the styles when NO_COLOR is set" $ do
      withShellIn aTerminal {noColor = Just "1"} $ \shell ends -> do
        shouldWritePlainTo shell ends Stdout
        shouldWritePlainTo shell ends Stderr

    it "keeps the styles when NO_COLOR is empty" $ do
      withShellIn aTerminal {noColor = Just ""} $ \shell ends ->
        shouldWriteStyledTo shell ends Stdout

    it "drops the styles when TERM is dumb" $ do
      withShellIn aTerminal {terminalType = Just "dumb"} $ \shell ends ->
        shouldWritePlainTo shell ends Stdout

    it "keeps the styles on CI" $ do
      withShellIn aTerminal {isOnCi = True} $ \shell ends ->
        shouldWriteStyledTo shell ends Stdout

    it "drops the styles when it couldn't check whether the output is a terminal" $ do
      withShellIn aTerminal {isOutputTerminal = Nothing} $ \shell ends ->
        shouldWritePlainTo shell ends Stdout
  where
    shouldWriteStyledTo shell ends outputStream = do
      writeLine shell outputStream styledText
      ends.readWrittenLine outputStream `shouldReturn` Just styledText

    shouldWritePlainTo shell ends outputStream = do
      writeLine shell outputStream styledText
      ends.readWrittenLine outputStream `shouldReturn` Just plainText

spec_getInteractiveTerminal :: Spec
spec_getInteractiveTerminal = do
  describe "getInteractiveTerminal" $ do
    it "gives one when the input and the output are terminals" $ do
      aTerminal `shouldGiveATerminalFor` Stdout

    it "gives none when the input isn't a terminal (e.g. `echo y | wasp uninstall`)" $ do
      aTerminal {isInputTerminal = Just False} `shouldGiveNoTerminalFor` Stdout

    it "gives none when the output that the questions go to isn't a terminal (e.g. `wasp new > log.txt`)" $ do
      aTerminal {isOutputTerminal = Just False} `shouldGiveNoTerminalFor` Stdout

    it "looks only at the output that the questions go to" $ do
      aTerminal {isErrorOutputTerminal = Just False} `shouldGiveATerminalFor` Stdout
      aTerminal {isErrorOutputTerminal = Just False} `shouldGiveNoTerminalFor` Stderr

    it "gives none on CI" $ do
      aTerminal {isOnCi = True} `shouldGiveNoTerminalFor` Stdout

    it "gives one when NO_COLOR is set or TERM is dumb" $ do
      aTerminal {noColor = Just "1"} `shouldGiveATerminalFor` Stdout
      aTerminal {terminalType = Just "dumb"} `shouldGiveATerminalFor` Stdout

    it "gives none when it couldn't check whether the input is a terminal" $ do
      aTerminal {isInputTerminal = Nothing} `shouldGiveNoTerminalFor` Stdout
  where
    surroundings `shouldGiveATerminalFor` outputStream =
      withShellIn surroundings $ \shell _ -> getInteractiveTerminal shell outputStream `shouldSatisfy` isJust

    surroundings `shouldGiveNoTerminalFor` outputStream =
      withShellIn surroundings $ \shell _ -> getInteractiveTerminal shell outputStream `shouldSatisfy` isNothing

spec_interactiveTerminal :: Spec
spec_interactiveTerminal = do
  describe "displayLine" $ do
    it "shows the line with its styles" $ withInteractiveTerminalIn aTerminal $ \terminal ends -> do
      displayLine terminal styledText
      ends.readWrittenLine Stdout `shouldReturn` Just styledText

    it "shows the line without styles when NO_COLOR is set" $ do
      withInteractiveTerminalIn aTerminal {noColor = Just "1"} $ \terminal ends -> do
        displayLine terminal styledText
        ends.readWrittenLine Stdout `shouldReturn` Just plainText

  describe "ask" $ do
    it "shows the text and gives back what the person typed" $ withInteractiveTerminalIn aTerminal $ \terminal ends -> do
      ends.typeLine "my-app"
      ask terminal "Enter the project name: " `shouldReturn` "my-app"
      -- The text has no line end of its own, so we end the line to read it.
      displayLine terminal ""
      ends.readWrittenLine Stdout `shouldReturn` Just "Enter the project name: "

    it "throws PromptInputEnded when the input ends (Ctrl+D)" $ withInteractiveTerminalIn aTerminal $ \terminal ends -> do
      ends.endInput
      ask terminal "Enter the project name: " `shouldThrow` (\PromptInputEnded -> True)

styledText :: String
styledText = "Run " ++ styleCode "wasp install"

plainText :: String
plainText = "Run wasp install"

-- | The surroundings of a shell in a normal terminal.
aTerminal :: Surroundings
aTerminal =
  Surroundings
    { isInputTerminal = Just True,
      isOutputTerminal = Just True,
      isErrorOutputTerminal = Just True,
      isOnCi = False,
      terminalType = Just "xterm-256color",
      noColor = Nothing
    }

-- | The other ends of a test shell's three streams.
data ShellEnds = ShellEnds
  { -- | Types a line into the shell's input, as a person would.
    typeLine :: String -> IO (),
    endInput :: IO (),
    -- | Reads the next line that the shell wrote to the output. Gives
    -- 'Nothing' if no line arrives within a second.
    readWrittenLine :: OutputStream -> IO (Maybe String)
  }

-- | Runs a test with a shell that believes it is in the given surroundings,
-- whatever its streams really are (they are pipes).
withShellIn :: Surroundings -> (Shell -> ShellEnds -> IO a) -> IO a
withShellIn surroundings test =
  withPipe $ \(input, typedInput) ->
    withPipe $ \(writtenOutput, output) ->
      withPipe $ \(writtenErrorOutput, errorOutput) -> do
        mapM_ (`hSetEncoding` utf8) [input, typedInput, writtenOutput, output, writtenErrorOutput, errorOutput]
        test
          (makeShell surroundings input output errorOutput)
          ShellEnds
            { typeLine = \line -> hPutStrLn typedInput line >> hFlush typedInput,
              endInput = hClose typedInput,
              readWrittenLine = \case
                Stdout -> readLineOrGiveUp writtenOutput
                Stderr -> readLineOrGiveUp writtenErrorOutput
            }

withInteractiveTerminalIn :: Surroundings -> (InteractiveTerminal -> ShellEnds -> Expectation) -> Expectation
withInteractiveTerminalIn surroundings test =
  withShellIn surroundings $ \shell ends ->
    case getInteractiveTerminal shell Stdout of
      Nothing -> expectationFailure "Expected to get an interactive terminal"
      Just terminal -> test terminal ends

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
