module Wasp.Cli.ShellTest where

import Control.Exception (bracket)
import Data.Maybe (isJust)
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hFlush, hGetLine, hPutStrLn, hSetBuffering, hSetEncoding, utf8)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell (Environment (..), InteractiveTerminal, PromptInputEnded (..), Shell (..), Stream (..), ask, displayLine, getInteractiveTerminal, makeOutput, newShellWith, writeLine)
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
    it "keeps the styles when the output is a terminal" $ withShellWhere everythingIsATerminal $ \shell ends -> do
      shouldWriteStyledTo shell ends Stdout
      shouldWriteStyledTo shell ends Stderr

    it "drops the styles when the output isn't a terminal (e.g. `wasp dev > log.txt`)" $ do
      withShellWhere (outputIsATerminal $ Just False) $ \shell ends ->
        shouldWritePlainTo shell ends Stdout

    it "decides for each output on its own (e.g. `wasp dev 2> errors.txt`)" $ do
      withShellWhere (errorOutputIsATerminal $ Just False) $ \shell ends -> do
        shouldWriteStyledTo shell ends Stdout
        shouldWritePlainTo shell ends Stderr

    it "drops the styles when NO_COLOR is set" $ do
      withShellWhere (withNoColor $ Just "1") $ \shell ends -> do
        shouldWritePlainTo shell ends Stdout
        shouldWritePlainTo shell ends Stderr

    it "keeps the styles when NO_COLOR is empty" $ do
      withShellWhere (withNoColor $ Just "") $ \shell ends ->
        shouldWriteStyledTo shell ends Stdout

    it "drops the styles when TERM is dumb" $ do
      withShellWhere (withTerminalType $ Just "dumb") $ \shell ends ->
        shouldWritePlainTo shell ends Stdout

    it "keeps the styles on CI" $ do
      withShellWhere onCi $ \shell ends ->
        shouldWriteStyledTo shell ends Stdout

    it "drops the styles when it couldn't check whether the output is a terminal" $ do
      withShellWhere (outputIsATerminal Nothing) $ \shell ends ->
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
      everythingIsATerminal `shouldGiveATerminalFor` Stdout

    it "gives none when the input isn't a terminal (e.g. `echo y | wasp uninstall`)" $ do
      inputIsATerminal (Just False) `shouldGiveNoTerminalFor` Stdout

    it "gives none when the output that the questions go to isn't a terminal (e.g. `wasp new > log.txt`)" $ do
      outputIsATerminal (Just False) `shouldGiveNoTerminalFor` Stdout

    it "looks only at the output that the questions go to" $ do
      errorOutputIsATerminal (Just False) `shouldGiveATerminalFor` Stdout
      errorOutputIsATerminal (Just False) `shouldGiveNoTerminalFor` Stderr

    it "gives none on CI" $ do
      onCi `shouldGiveNoTerminalFor` Stdout

    it "gives one when NO_COLOR is set or TERM is dumb" $ do
      withNoColor (Just "1") `shouldGiveATerminalFor` Stdout
      withTerminalType (Just "dumb") `shouldGiveATerminalFor` Stdout

    it "gives none when it couldn't check whether the input is a terminal" $ do
      inputIsATerminal Nothing `shouldGiveNoTerminalFor` Stdout
  where
    change `shouldGiveATerminalFor` outputStream =
      withShellWhere change $ \shell _ -> isJust (getInteractiveTerminal shell outputStream) `shouldBe` True

    change `shouldGiveNoTerminalFor` outputStream =
      withShellWhere change $ \shell _ -> isJust (getInteractiveTerminal shell outputStream) `shouldBe` False

spec_interactiveTerminal :: Spec
spec_interactiveTerminal = do
  describe "displayLine" $ do
    it "shows the line with its styles" $ withInteractiveTerminalWhere everythingIsATerminal $ \terminal ends -> do
      displayLine terminal styledText
      ends.readWrittenLine Stdout `shouldReturn` Just styledText

    it "shows the line without styles when NO_COLOR is set" $ do
      withInteractiveTerminalWhere (withNoColor $ Just "1") $ \terminal ends -> do
        displayLine terminal styledText
        ends.readWrittenLine Stdout `shouldReturn` Just plainText

  describe "ask" $ do
    it "shows the text and gives back what the person typed" $ withInteractiveTerminalWhere everythingIsATerminal $ \terminal ends -> do
      ends.typeLine "my-app"
      ask terminal "Enter the project name: " `shouldReturn` "my-app"
      -- The text has no line end of its own, so we end the line to read it.
      displayLine terminal ""
      ends.readWrittenLine Stdout `shouldReturn` Just "Enter the project name: "

    it "throws PromptInputEnded when the input ends (Ctrl+D)" $ withInteractiveTerminalWhere everythingIsATerminal $ \terminal ends -> do
      ends.endInput
      ask terminal "Enter the project name: " `shouldThrow` (\PromptInputEnded -> True)

styledText :: String
styledText = "Run " ++ styleCode "wasp install"

plainText :: String
plainText = "Run wasp install"

-- | The other ends of a test shell's three streams.
data ShellEnds = ShellEnds
  { -- | Types a line into the shell's input, as a person would.
    typeLine :: String -> IO (),
    endInput :: IO (),
    -- | Reads the next line that the shell wrote to the output. Gives
    -- 'Nothing' if no line arrives within a second.
    readWrittenLine :: OutputStream -> IO (Maybe String)
  }

-- | What a test wants its shell to take as true about where it runs.
data Situation = Situation
  { isInputATerminal :: Maybe Bool,
    isOutputATerminal :: Maybe Bool,
    isErrorOutputATerminal :: Maybe Bool,
    environment :: Environment
  }

-- | Runs a test with a shell that takes itself to be in a normal terminal,
-- except for what the given function changes. Its streams are really pipes.
withShellWhere :: (Situation -> Situation) -> (Shell -> ShellEnds -> IO a) -> IO a
withShellWhere change test =
  withPipe $ \(input, typedInput) ->
    withPipe $ \(writtenOutput, output) ->
      withPipe $ \(writtenErrorOutput, errorOutput) -> do
        mapM_ (`hSetEncoding` utf8) [input, typedInput, writtenOutput, output, writtenErrorOutput, errorOutput]
        test
          Shell
            { input = Stream input situation.isInputATerminal,
              output = makeOutput situation.environment $ Stream output situation.isOutputATerminal,
              errorOutput = makeOutput situation.environment $ Stream errorOutput situation.isErrorOutputATerminal
            }
          ShellEnds
            { typeLine = \line -> hPutStrLn typedInput line >> hFlush typedInput,
              endInput = hClose typedInput,
              readWrittenLine = \case
                Stdout -> readLineOrGiveUp writtenOutput
                Stderr -> readLineOrGiveUp writtenErrorOutput
            }
  where
    situation =
      change
        Situation
          { isInputATerminal = Just True,
            isOutputATerminal = Just True,
            isErrorOutputATerminal = Just True,
            environment = Environment {isOnCi = False, terminalType = Just "xterm-256color", noColor = Nothing}
          }

withInteractiveTerminalWhere :: (Situation -> Situation) -> (InteractiveTerminal -> ShellEnds -> Expectation) -> Expectation
withInteractiveTerminalWhere change test =
  withShellWhere change $ \shell ends ->
    case getInteractiveTerminal shell Stdout of
      Nothing -> expectationFailure "Expected to get an interactive terminal"
      Just terminal -> test terminal ends

everythingIsATerminal :: Situation -> Situation
everythingIsATerminal = id

inputIsATerminal :: Maybe Bool -> Situation -> Situation
inputIsATerminal answer situation = situation {isInputATerminal = answer}

outputIsATerminal :: Maybe Bool -> Situation -> Situation
outputIsATerminal answer situation = situation {isOutputATerminal = answer}

errorOutputIsATerminal :: Maybe Bool -> Situation -> Situation
errorOutputIsATerminal answer situation = situation {isErrorOutputATerminal = answer}

onCi :: Situation -> Situation
onCi = changeEnvironment $ \environment -> environment {isOnCi = True}

withTerminalType :: Maybe String -> Situation -> Situation
withTerminalType value = changeEnvironment $ \environment -> environment {terminalType = value}

withNoColor :: Maybe String -> Situation -> Situation
withNoColor value = changeEnvironment $ \environment -> environment {noColor = value}

changeEnvironment :: (Environment -> Environment) -> Situation -> Situation
changeEnvironment change situation = situation {environment = change situation.environment}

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
