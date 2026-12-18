module Wasp.Cli.ShellTest where

import Control.Exception (bracket, evaluate)
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hGetLine, hSetBuffering, hSetEncoding, utf8)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec
import Wasp.Cli.Shell (Shell, newShellWith, writeLine)
import Wasp.Util.IO.Process (OutputStream (..))

spec_writeLine :: Spec
spec_writeLine = do
  it "writes the text as a line" $ withShell $ \shell readWrittenLine -> do
    writeLine shell Stderr "Hello"
    readWrittenLine `shouldReturn` Just "Hello"

  it "flushes the line right away" $ withShell $ \shell readWrittenLine -> do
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

-- | Gives the action a shell and a way to read the next line that the shell
-- wrote to its error output, which is 'Nothing' if no line arrives in time.
withShell :: (Shell -> IO (Maybe String) -> IO a) -> IO a
withShell action =
  withPipe $ \(inputReadEnd, _) ->
    withPipe $ \(_, outputWriteEnd) ->
      withPipe $ \(errorOutputReadEnd, errorOutputWriteEnd) -> do
        mapM_ (`hSetEncoding` utf8) [errorOutputReadEnd, errorOutputWriteEnd]
        -- With block buffering, a short text stays in memory until someone
        -- flushes it. So a line reaches the reader only if the shell flushed
        -- it, which is how the tests can tell. We use the error output for
        -- this because the shell sets its own buffering on the other one.
        hSetBuffering errorOutputWriteEnd (BlockBuffering Nothing)
        shell <- newShellWith inputReadEnd outputWriteEnd errorOutputWriteEnd
        action shell (timeout oneSecond $ hGetLine errorOutputReadEnd >>= evaluate)
  where
    oneSecond = 1000000

withPipe :: ((Handle, Handle) -> IO a) -> IO a
withPipe = bracket createPipe closeBothEnds
  where
    -- The write end goes first: closing it flushes what is still buffered,
    -- which fails once nobody can read it.
    closeBothEnds (readEnd, writeEnd) = hClose writeEnd >> hClose readEnd
