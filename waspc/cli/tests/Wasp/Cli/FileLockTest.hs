module Wasp.Cli.FileLockTest where

import Control.Exception (ErrorCall (..), try)
import qualified Data.ByteString.Lazy as BL
import StrongPath (relfile, (</>))
import qualified StrongPath as SP
import System.Directory (doesFileExist)
import Test.Hspec
import Wasp.Cli.FileLock (isFileLockHeld, overwriteFileLock, tryWithFileLock, withFileLock)
import Wasp.Cli.FileSystem (withTempDir)

spec_FileLock :: Spec
spec_FileLock = do
  describe "isFileLockHeld" $ do
    it "returns False and doesn't create the file when it doesn't exist" $
      withTempDir $ \tempDir -> do
        let lockFilePath = tempDir </> [relfile|.test.lock|]
        isFileLockHeld lockFilePath `shouldReturn` False
        doesFileExist (SP.fromAbsFile lockFilePath) `shouldReturn` False

  describe "withFileLock" $ do
    it "creates the lock file and releases it when the action finishes" $
      withTempDir $ \tempDir -> do
        let lockFilePath = tempDir </> [relfile|nested/.test.lock|]
        withFileLock lockFilePath $ \_ ->
          doesFileExist (SP.fromAbsFile lockFilePath) `shouldReturn` True
        isFileLockHeld lockFilePath `shouldReturn` False

    it "releases the lock when the action throws" $
      withTempDir $ \tempDir -> do
        let lockFilePath = tempDir </> [relfile|.test.lock|]
        result <- try $ withFileLock lockFilePath $ \_ -> error "boom"
        case result of
          Left (ErrorCall _) -> return ()
          Right () -> expectationFailure "Expected action to throw"
        isFileLockHeld lockFilePath `shouldReturn` False

  describe "tryWithFileLock" $ do
    it "acquires an unlocked file and releases it on exit" $
      withTempDir $ \tempDir -> do
        let lockFilePath = tempDir </> [relfile|.test.lock|]
        tryWithFileLock lockFilePath $ \case
          Just _ -> doesFileExist (SP.fromAbsFile lockFilePath) `shouldReturn` True
          Nothing -> expectationFailure "Expected to acquire file lock"
        isFileLockHeld lockFilePath `shouldReturn` False

  describe "overwriteFileLock" $ do
    it "replaces existing contents completely, even when the new content is shorter" $
      withTempDir $ \tempDir -> do
        let lockFilePath = tempDir </> [relfile|.test.lock|]
        withFileLock lockFilePath $ \fileLock -> do
          overwriteFileLock fileLock "longer-initial-content"
          overwriteFileLock fileLock "short"
        BL.readFile (SP.fromAbsFile lockFilePath) `shouldReturn` "short"
