module Wasp.Cli.DevStatusTest where

import Control.Exception (ErrorCall (..), bracket, try)
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.Cli.DevStatus.Internal
  ( DevStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    DevUrls (..),
    GeneratedAppStatus (..),
    applyEvent,
    makeInitialDevStatus,
    readDevStatusFile,
    readDevStatusInDir,
    removeDevStatusFile,
    withDevStatusReportingInDir,
    writeDevStatusFile,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Data qualified as ProjectLock.Data
import Wasp.Cli.ProjectLock.Handle (ProjectLock, acquireProjectLock, releaseProjectLock)
import Wasp.Cli.Util.Claimable (Claimable (..))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatus :: Spec
spec_DevStatus = do
  describe "applyEvent" $ do
    it "updates dev URLs on DevUrlsUpdated without changing claim state" $
      applyEvent (DevUrlsUpdated devUrls) (Claimed initialDevStatus)
        `shouldBe` Claimed initialDevStatus {urls = Just devUrls}

    it "transitions generatedApp across compile events and marks results unclaimed" $ do
      let upToDateStatus = applyEvent (CompileSucceeded ["warn"]) (Claimed initialDevStatus)
      upToDateStatus `shouldBe` Unclaimed initialDevStatus {generatedApp = UpToDate ["warn"]}
      applyEvent CompileStarted upToDateStatus `shouldBe` Unclaimed initialDevStatus {generatedApp = Compiling}
      applyEvent (CompileFailed ["warn"] ["err"]) (Claimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {generatedApp = CompilationFailed ["warn"] ["err"]}

  describe "withDevStatusReportingInDir" $ do
    it "writes the initial dev status file" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

    it "removes the file once the action finishes" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ -> return ()
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "removes the file when the action throws" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        result <- try $ withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ -> error "boom"
        case result of
          Left (ErrorCall _) -> return ()
          Right () -> expectationFailure "Expected action to throw"
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "overwrites a stale dev status file from a previous crashed session" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        let staleStatus = (makeInitialDevStatus 999) {generatedApp = UpToDate []}
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordEvent" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordEvent $ CompileSucceeded []
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus {generatedApp = UpToDate []}

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          removeDevStatusFile waspProjectDir
          devStatusReporter.recordEvent CompileStarted
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "claimDevStatus" $ do
    it "returns Nothing initially, returns Just once after a compile outcome, then Nothing" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.claimDevStatus `shouldReturn` Nothing
          devStatusReporter.recordEvent $ CompileSucceeded ["warn"]
          devStatusReporter.claimDevStatus `shouldReturn` Just initialDevStatus {generatedApp = UpToDate ["warn"]}
          devStatusReporter.claimDevStatus `shouldReturn` Nothing

  describe "readDevStatusInDir" $ do
    it "returns Nothing when no lock is held, even if a stale status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        readDevStatusInDir waspProjectDir `shouldReturn` Nothing
  where
    testPid = 42
    initialDevStatus = makeInitialDevStatus testPid
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    bracket
      (acquireProjectLock waspProjectDir $ Just ProjectLock.Data.Compiling)
      (mapM_ releaseProjectLock)
      $ \case
        Right projectLock -> action projectLock waspProjectDir
        Left _ -> error "Expected to acquire project lock in fresh temp dir"
