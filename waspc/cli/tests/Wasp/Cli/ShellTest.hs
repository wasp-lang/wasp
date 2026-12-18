module Wasp.Cli.ShellTest where

import Control.Exception (bracket)
import Data.Maybe (isJust)
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hGetLine, hSetBuffering, hSetEncoding, utf8)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell (Output (..), Shell (..), Stream (..), getInteractiveTerminal, newShellWith, writeLine)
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
    it "keeps the styles on an output that can show them" $ withShellWhere id $ \shell readWrittenLine -> do
      writeLine shell Stdout styledText
      readWrittenLine `shouldReturn` Just styledText

    it "drops the styles on an output that can't show them" $ withShellWhere outputCannotShowStyles $ \shell readWrittenLine -> do
      writeLine shell Stdout styledText
      readWrittenLine `shouldReturn` Just "Run wasp install"
  where
    styledText = "Run " ++ styleCode "wasp install"

spec_getInteractiveTerminal :: Spec
spec_getInteractiveTerminal = do
  describe "getInteractiveTerminal" $ do
    it "gives one when the input is a terminal and someone is watching the output" $ do
      id `shouldGiveATerminal` True

    it "gives none when the input isn't a terminal" $ do
      inputIsNotATerminal `shouldGiveATerminal` False

    it "gives none when nobody is watching the output" $ do
      outputIsNotWatched `shouldGiveATerminal` False
  where
    change `shouldGiveATerminal` expected =
      withShellWhere change $ \shell _ -> isJust (getInteractiveTerminal shell Stdout) `shouldBe` expected

-- | Runs a test with a shell whose input is a terminal and whose output is
-- watched and can show styles, except for what the given function changes.
-- The test also gets a way to read the next line written to the output.
--
-- The streams are really pipes. The shell only goes by what it is told here.
withShellWhere :: (Shell -> Shell) -> (Shell -> IO (Maybe String) -> IO a) -> IO a
withShellWhere change test =
  withPipe $ \(input, _typedInput) ->
    withPipe $ \(writtenOutput, output) -> do
      hSetEncoding output utf8
      hSetEncoding writtenOutput utf8
      let watchedOutput = Output {stream = Stream output (Just True), isWatched = True, canShowStyles = True}
      test
        (change Shell {input = Stream input (Just True), output = watchedOutput, errorOutput = watchedOutput})
        (readLineOrGiveUp writtenOutput)

inputIsNotATerminal :: Shell -> Shell
inputIsNotATerminal shell = shell {input = (input shell) {isATerminal = Just False}}

outputIsNotWatched :: Shell -> Shell
outputIsNotWatched shell = shell {output = (output shell) {isWatched = False}}

outputCannotShowStyles :: Shell -> Shell
outputCannotShowStyles shell = shell {output = (output shell) {canShowStyles = False}}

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
