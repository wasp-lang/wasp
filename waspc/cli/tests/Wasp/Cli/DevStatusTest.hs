module Wasp.Cli.DevStatusTest where

import Control.Exception (ErrorCall (..), try)
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.Cli.DevStatus.Internal
  ( CompileVersion (..),
    DevStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    DevUrls (..),
    GeneratedAppStatus (..),
    applyEvent,
    isServerUpToDate,
    makeInitialDevStatus,
    readDevStatusFile,
    readDevStatusInDir,
    removeDevStatusFile,
    withDevStatusReportingInDir,
    writeDevStatusFile,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, tryWithProjectLock)
import Wasp.Cli.Util.Claimable (Claimable (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus (..))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatus :: Spec
spec_DevStatus = do
  describe "applyEvent" $ do
    it "updates dev URLs on DevUrlsUpdated without changing claim state" $
      applyEvent (DevUrlsUpdated devUrls) (Claimed initialDevStatus)
        `shouldBe` Claimed initialDevStatus {urls = Just devUrls}

    it "transitions generatedApp across compile events and marks results unclaimed" $ do
      let upToDateStatus = applyEvent (InitialCompileSucceeded ["warn"]) (Claimed initialDevStatus)
      upToDateStatus `shouldBe` Unclaimed initialDevStatus {generatedApp = UpToDate InitialCompile ["warn"]}
      applyEvent CompileStarted upToDateStatus `shouldBe` Unclaimed initialDevStatus {generatedApp = Compiling}
      applyEvent (RecompileSucceeded t1 ["warn"]) (Claimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {generatedApp = UpToDate (RecompiledAt t1) ["warn"]}
      applyEvent (CompileFailed ["warn"] ["err"]) (Claimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {generatedApp = CompilationFailed ["warn"] ["err"]}

    it "updates server status on ServerStatusChanged without changing claim state" $
      applyEvent (ServerStatusChanged $ ServerRunning t1) (Claimed initialDevStatus)
        `shouldBe` Claimed (makeDevStatus Compiling (ServerRunning t1))

  describe "isServerUpToDate" $ do
    it "is True when initial compile is up to date and server is running" $
      isServerUpToDate (makeDevStatus (UpToDate InitialCompile []) (ServerRunning t1))
        `shouldBe` True

    it "is True when server started at or after latest recompile" $ do
      isServerUpToDate (makeDevStatus (UpToDate (RecompiledAt t1) []) (ServerRunning t1))
        `shouldBe` True
      isServerUpToDate (makeDevStatus (UpToDate (RecompiledAt t1) []) (ServerRunning t2))
        `shouldBe` True

    it "is False when server is running an older compile or not running" $ do
      isServerUpToDate (makeDevStatus (UpToDate (RecompiledAt t2) []) (ServerRunning t1))
        `shouldBe` False
      isServerUpToDate (makeDevStatus Compiling (ServerRunning t1))
        `shouldBe` False
      isServerUpToDate (makeDevStatus (UpToDate InitialCompile []) ServerUpdating)
        `shouldBe` False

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
        let staleStatus = (makeInitialDevStatus 999) {generatedApp = UpToDate InitialCompile []}
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordEvent" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordEvent $ InitialCompileSucceeded []
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus {generatedApp = UpToDate InitialCompile []}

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
          devStatusReporter.recordEvent $ InitialCompileSucceeded ["warn"]
          devStatusReporter.claimDevStatus `shouldReturn` Just initialDevStatus {generatedApp = UpToDate InitialCompile ["warn"]}
          devStatusReporter.claimDevStatus `shouldReturn` Nothing

  describe "readDevStatusInDir" $ do
    it "returns Nothing when no lock is held, even if a stale status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        readDevStatusInDir waspProjectDir `shouldReturn` Nothing
  where
    testPid = 42
    initialDevStatus = makeInitialDevStatus testPid
    makeDevStatus generatedApp server =
      DevStatus {pid = testPid, urls = Nothing, generatedApp, server}
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    t1 = UTCTime (fromGregorian 2026 1 1) 10
    t2 = UTCTime (fromGregorian 2026 1 1) 20

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    tryWithProjectLock waspProjectDir $ \case
      Right projectLock -> action projectLock waspProjectDir
      Left _ -> error "Expected to acquire project lock in fresh temp dir"
