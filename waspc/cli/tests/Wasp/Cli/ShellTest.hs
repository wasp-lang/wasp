module Wasp.Cli.ShellTest where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (bracket)
import Data.Maybe (isJust)
import GHC.IO.BufferedIO qualified as BufferedIO
import GHC.IO.Device qualified as Device
import GHC.IO.FD qualified as FD
import GHC.IO.Handle (mkFileHandle)
import System.Environment (lookupEnv)
import System.Environment.Blank (setEnv, unsetEnv)
import System.IO (BufferMode (BlockBuffering), Handle, IOMode (..), hClose, hGetLine, hSetBuffering, hSetEncoding, nativeNewlineMode, utf8)
import System.IO.Unsafe (unsafePerformIO)
import System.Process (createPipe, createPipeFd)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell (Shell, getInteractiveTerminal, newShellWith, writeLine)
import Wasp.Util (ciEnvVarNames)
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
    it "keeps the styles when the output is a terminal" $ do
      withShellOn ATerminal ATerminal [] `shouldWrite` styledText

    it "drops the styles when the output isn't a terminal (e.g. `wasp dev > log.txt`)" $ do
      withShellOn ATerminal NotATerminal [] `shouldWrite` plainText

    it "drops the styles when TERM is dumb" $ do
      withShellOn ATerminal ATerminal [("TERM", "dumb")] `shouldWrite` plainText

    it "drops the styles when NO_COLOR is set" $ do
      withShellOn ATerminal ATerminal [("NO_COLOR", "1")] `shouldWrite` plainText

    it "keeps the styles when NO_COLOR is empty" $ do
      withShellOn ATerminal ATerminal [("NO_COLOR", "")] `shouldWrite` styledText

    it "keeps the styles on CI" $ do
      withShellOn ATerminal ATerminal [("CI", "true")] `shouldWrite` styledText
  where
    runWithShell `shouldWrite` expectedText =
      runWithShell $ \shell readWrittenLine -> do
        writeLine shell Stdout styledText
        readWrittenLine `shouldReturn` Just expectedText

    styledText = "Run " ++ styleCode "wasp install"
    plainText = "Run wasp install"

spec_getInteractiveTerminal :: Spec
spec_getInteractiveTerminal = do
  describe "getInteractiveTerminal" $ do
    it "gives one when the input and the output are terminals" $ do
      withShellOn ATerminal ATerminal [] `shouldGiveATerminal` True

    it "gives none when the input isn't a terminal (e.g. `echo y | wasp uninstall`)" $ do
      withShellOn NotATerminal ATerminal [] `shouldGiveATerminal` False

    it "gives none when the output isn't a terminal (e.g. `wasp new > log.txt`)" $ do
      withShellOn ATerminal NotATerminal [] `shouldGiveATerminal` False

    it "gives none on CI" $ do
      withShellOn ATerminal ATerminal [("CI", "true")] `shouldGiveATerminal` False
  where
    runWithShell `shouldGiveATerminal` expected =
      runWithShell $ \shell _ -> isJust (getInteractiveTerminal shell Stdout) `shouldBe` expected

data StreamKind = ATerminal | NotATerminal

-- | Runs a test with a shell that is made the way Wasp makes its own, on an
-- input and an output of the given kinds and with the given environment
-- variables set. The test also gets a way to read the next line written to
-- the output.
withShellOn :: StreamKind -> StreamKind -> [(String, String)] -> (Shell -> IO (Maybe String) -> IO a) -> IO a
withShellOn inputKind outputKind variables test =
  withEnvironment variables $
    withPipeOf inputKind NotATerminal $ \(input, _typedInput) ->
      withPipeOf NotATerminal outputKind $ \(writtenOutput, output) ->
        withPipe $ \(_writtenErrorOutput, errorOutput) -> do
          shell <- newShellWith input output errorOutput
          test shell (readLineOrGiveUp writtenOutput)

-- | Runs the action with only the given variables set, out of those that the
-- shell looks at. It puts back what was there before.
--
-- The environment belongs to the whole process, so these run one at a time.
withEnvironment :: [(String, String)] -> IO a -> IO a
withEnvironment variables action =
  withMVar environmentLock $ \_ ->
    bracket
      (mapM (\name -> (name,) <$> lookupEnv name) namesTheShellLooksAt)
      (mapM_ restore)
      (const $ mapM_ unsetEnv namesTheShellLooksAt >> mapM_ (\(name, value) -> setEnv name value True) variables >> action)
  where
    namesTheShellLooksAt = ["TERM", "NO_COLOR"] ++ ciEnvVarNames

    restore (name, Nothing) = unsetEnv name
    restore (name, Just value) = setEnv name value True

environmentLock :: MVar ()
environmentLock = unsafePerformIO $ newMVar ()
{-# NOINLINE environmentLock #-}

-- | Like 'withPipe', with each end either an ordinary one or one that says it
-- is a terminal.
withPipeOf :: StreamKind -> StreamKind -> ((Handle, Handle) -> IO a) -> IO a
withPipeOf readEndKind writeEndKind = bracket open closeBothEnds
  where
    open = do
      (readFd, writeFd) <- createPipeFd
      (,) <$> makeHandle readEndKind readFd ReadMode <*> makeHandle writeEndKind writeFd WriteMode

    makeHandle kind fd mode = do
      (device, _) <- FD.mkFD fd mode Nothing False False
      case kind of
        ATerminal -> mkFileHandle (FakeTerminal device) "<fake terminal>" mode (Just utf8) nativeNewlineMode
        NotATerminal -> mkFileHandle device "<pipe>" mode (Just utf8) nativeNewlineMode

    closeBothEnds (readEnd, writeEnd) = hClose writeEnd >> hClose readEnd

-- | What is under a handle. This one is an ordinary file descriptor that
-- answers yes when asked whether it is a terminal, which is the question that
-- the shell asks ('hIsTerminalDevice'). Everything else goes to the file
-- descriptor as it is.
newtype FakeTerminal = FakeTerminal FD.FD

instance Device.IODevice FakeTerminal where
  isTerminal _ = return True
  ready (FakeTerminal fd) = Device.ready fd
  close (FakeTerminal fd) = Device.close fd
  devType (FakeTerminal fd) = Device.devType fd

instance Device.RawIO FakeTerminal where
  read (FakeTerminal fd) = Device.read fd
  readNonBlocking (FakeTerminal fd) = Device.readNonBlocking fd
  write (FakeTerminal fd) = Device.write fd
  writeNonBlocking (FakeTerminal fd) = Device.writeNonBlocking fd

instance BufferedIO.BufferedIO FakeTerminal where
  newBuffer (FakeTerminal fd) = BufferedIO.newBuffer fd
  fillReadBuffer (FakeTerminal fd) = BufferedIO.fillReadBuffer fd
  fillReadBuffer0 (FakeTerminal fd) = BufferedIO.fillReadBuffer0 fd
  flushWriteBuffer (FakeTerminal fd) = BufferedIO.flushWriteBuffer fd
  flushWriteBuffer0 (FakeTerminal fd) = BufferedIO.flushWriteBuffer0 fd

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
