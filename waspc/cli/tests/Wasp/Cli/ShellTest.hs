module Wasp.Cli.ShellTest where

import Control.Exception (bracket)
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hFlush, hGetLine, hPutStrLn, hSetBuffering, hSetEncoding, utf8)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell.Internal (InteractiveTerminal (..), PromptInputEnded (..), Shell (..), Stream (..), ask, displayLine, getInteractiveTerminal, writeLine)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle (styleCode)

spec_writeLine :: Spec
spec_writeLine = do
  it "writes the text as a line" $ withShell $ \shell user -> do
    writeLine shell Stdout "Hello"
    user.readWrittenLine Stdout `shouldReturn` Just "Hello"

  it "flushes the line right away, regardless of the output's buffering setting" $ withShell $ \shell user -> do
    writeLine shell Stdout "First"
    user.readWrittenLine Stdout `shouldReturn` Just "First"
    writeLine shell Stdout "Second"
    user.readWrittenLine Stdout `shouldReturn` Just "Second"

  it "writes only to the stream it was given" $ withShell $ \shell user -> do
    writeLine shell Stderr "Hello"
    user.readWrittenLine Stdout `shouldReturn` Nothing
    user.readWrittenLine Stderr `shouldReturn` Just "Hello"

  it "writes a character that can't be encoded as a replacement character" $ withShell $ \shell user -> do
    writeLine shell Stdout $ "caf" ++ [undecodableByteStandIn] ++ ".txt"
    user.readWrittenLine Stdout `shouldReturn` Just ("caf" ++ [replacementCharacter] ++ ".txt")

  it "writes nothing when building the text fails partway" $ withShell $ \shell user -> do
    writeLine shell Stdout ("Written before the failure" ++ error "Failed to build the text")
      `shouldThrow` errorCall "Failed to build the text"
    writeLine shell Stdout "Written after the failure"
    user.readWrittenLine Stdout `shouldReturn` Just "Written after the failure"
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
    plainText = "Run wasp install"

spec_getInteractiveTerminal :: Spec
spec_getInteractiveTerminal = do
  describe "getInteractiveTerminal" $ do
    it "gives one when the input and the output are terminals" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal shell Stdout `shouldBe` Just (InteractiveTerminal shell Stdout)

    it "gives none when the input isn't a terminal (e.g. `echo y | wasp uninstall`)" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal (withNonTerminalInput shell) Stdout `shouldBe` Nothing

    it "gives none when the output isn't a terminal (e.g. `wasp new > log.txt`)" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal (withNonTerminalOutput shell) Stdout `shouldBe` Nothing

    it "gives none on CI" $ withTerminalShell $ \shell _ -> do
      getInteractiveTerminal shell {isOnCi = True} Stdout `shouldBe` Nothing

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
      user.typeLine "my-app"
      ask terminal "Enter the project name: " `shouldReturn` "my-app"
      -- The text has no line end of its own, so we end the line to read it.
      displayLine terminal ""
      user.readWrittenLine Stdout `shouldReturn` Just "Enter the project name: "

    it "throws PromptInputEnded when the input ends (Ctrl+D)" $ withInteractiveTerminal $ \terminal user -> do
      user.endInput
      ask terminal "Enter the project name: " `shouldThrow` (\PromptInputEnded -> True)

-- | Whoever is at a test shell: they type into its input and read its output.
data ShellUser = ShellUser
  { typeLine :: String -> IO (),
    endInput :: IO (),
    -- | Reads the next line that the shell wrote to the given output. Gives
    -- 'Nothing' if no line arrives within a second.
    readWrittenLine :: OutputStream -> IO (Maybe String)
  }

-- | Runs a test with a shell whose streams are pipes.
withShell :: (Shell -> ShellUser -> IO a) -> IO a
withShell test =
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
        test
          Shell
            { input = Stream input (Just False),
              output = Stream output (Just False),
              errorOutput = Stream errorOutput (Just False),
              isOnCi = False,
              isTerminalDumb = False,
              isColorTurnedOff = False
            }
          ShellUser
            { typeLine = \line -> hPutStrLn typedInput line >> hFlush typedInput,
              endInput = hClose typedInput,
              readWrittenLine = \outputStream -> readLineOrGiveUp $ case outputStream of
                Stdout -> writtenOutput
                Stderr -> writtenErrorOutput
            }

-- | Like 'withShell', with a shell that takes all its streams to be terminals.
-- The shell only goes by what it is told here.
withTerminalShell :: (Shell -> ShellUser -> IO a) -> IO a
withTerminalShell test = withShell $ \shell -> test (withAllStreamsAsTerminals shell)
  where
    withAllStreamsAsTerminals shell =
      shell
        { input = asTerminal (input shell),
          output = asTerminal (output shell),
          errorOutput = asTerminal (errorOutput shell)
        }

    asTerminal stream = stream {isATerminal = Just True}

withNonTerminalInput :: Shell -> Shell
withNonTerminalInput shell = shell {input = (input shell) {isATerminal = Just False}}

withNonTerminalOutput :: Shell -> Shell
withNonTerminalOutput shell = shell {output = (output shell) {isATerminal = Just False}}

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
readLineOrGiveUp handle = timeout oneSecondInMicroseconds $ hGetLine handle
  where
    oneSecondInMicroseconds = 1000000

withPipe :: ((Handle, Handle) -> IO a) -> IO a
withPipe = bracket createPipe closeBothEnds
  where
    -- The write end goes first: closing it flushes what is still buffered,
    -- which fails once nobody can read it.
    closeBothEnds (readEnd, writeEnd) = hClose writeEnd >> hClose readEnd
