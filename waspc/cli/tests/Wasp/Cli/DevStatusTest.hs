{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatusTest where

import Control.Exception (ErrorCall (..), try)
import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Network.URI (parseURI)
import StrongPath qualified as SP
import System.Exit (ExitCode (..))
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
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatus :: Spec
spec_DevStatus = do
  describe "DevStatus JSON roundtrip" $
    mapM_
      ( \serverStatus -> it (show serverStatus) $ do
          let devStatus = devStatusWith Compiling serverStatus
          Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
      )
      [ ServerRunning compileTime,
        ServerUpdating,
        ServerDown ServerCompilationFailed,
        ServerDown ServerBundlingFailed,
        ServerDown $ ServerProcessExited ExitSuccess,
        ServerDown $ ServerProcessExited $ ExitFailure 1
      ]

  describe "isServerUpToDate" $ do
    it "is true for a running server before the first recompile" $
      isServerUpToDate (devStatusWith (UpToDate InitialCompile []) $ ServerRunning compileTime) `shouldBe` True
    it "is true for a running server built for the latest compile" $
      isServerUpToDate (devStatusWith (UpToDate (RecompiledAt compileTime) []) $ ServerRunning compileTime) `shouldBe` True
    it "is false for a running server built for an older compile" $
      isServerUpToDate (devStatusWith (UpToDate (RecompiledAt laterCompileTime) []) $ ServerRunning compileTime) `shouldBe` False
    it "is false while the generated app isn't up to date" $
      isServerUpToDate (devStatusWith Compiling $ ServerRunning compileTime) `shouldBe` False
    it "is false while the server is updating" $
      isServerUpToDate (devStatusWith (UpToDate InitialCompile []) ServerUpdating) `shouldBe` False

  describe "applyEvent" $ do
    it "marks compile outcomes as Unclaimed" $ do
      applyEvent (InitialCompileSucceeded ["warn 1"]) (Claimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {generatedApp = UpToDate InitialCompile ["warn 1"]}
      applyEvent (RecompileSucceeded compileTime ["warn 1"] DbUpToDate) (Claimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {generatedApp = UpToDate (RecompiledAt compileTime) ["warn 1"], database = Just DbUpToDate}
      applyEvent (CompileFailed ["warn 1"] ["err 1"]) (Claimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {generatedApp = CompilationFailed ["warn 1"] ["err 1"]}

    it "preserves Claimed and Unclaimed for non-compile-outcome events" $ do
      let runningServer = ServerRunning compileTime
      applyEvent (ServerStatusChanged runningServer) (Claimed initialDevStatus)
        `shouldBe` Claimed initialDevStatus {server = runningServer}
      applyEvent (ServerStatusChanged runningServer) (Unclaimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {server = runningServer}
      applyEvent CompileStarted (Claimed initialDevStatus)
        `shouldBe` Claimed initialDevStatus {generatedApp = Compiling}

  describe "applyEvent" $ do
    it "updates dev URLs on DevUrlsUpdated" $
      applyEvent (DevUrlsUpdated devUrls) initialDevStatus
        `shouldBe` initialDevStatus {urls = Just devUrls}

    it "transitions generatedApp across compile events" $ do
      let upToDateStatus = applyEvent InitialCompileSucceeded initialDevStatus
      upToDateStatus `shouldBe` initialDevStatus {generatedApp = UpToDate InitialCompile}
      applyEvent CompileStarted upToDateStatus `shouldBe` initialDevStatus {generatedApp = Compiling}
      applyEvent (RecompileSucceeded compileTime DbUpToDate) initialDevStatus
        `shouldBe` initialDevStatus
          { generatedApp = UpToDate $ RecompiledAt compileTime,
            database = Just DbUpToDate
          }
      applyEvent CompileFailed upToDateStatus `shouldBe` initialDevStatus {generatedApp = CompilationFailed}

    it "updates server on ServerStatusChanged" $
      applyEvent (ServerStatusChanged $ ServerRunning compileTime) initialDevStatus
        `shouldBe` devStatusWith Compiling (ServerRunning compileTime)

    it "updates database on DbMigrationChecked" $
      applyEvent (DbMigrationChecked DbUpToDate) initialDevStatus
        `shouldBe` initialDevStatus {database = Just DbUpToDate}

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
    it "doesn't rewrite the file when the status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          removeDevStatusFile waspProjectDir
          devStatusReporter.recordEvent CompileStarted
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "updates generatedApp and database in one write on RecompileSucceeded" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordEvent $ RecompileSucceeded compileTime ["warn 1"] DbUpToDate
          let expectedStatus =
                initialDevStatus
                  { generatedApp = UpToDate (RecompiledAt compileTime) ["warn 1"],
                    database = Just DbUpToDate
                  }
          readDevStatusFile waspProjectDir `shouldReturn` Just expectedStatus

  describe "claimDevStatus" $ do
    it "returns Nothing before any compile result is recorded" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter ->
          devStatusReporter.claimDevStatus `shouldReturn` Nothing

    it "returns DevStatus once after initial compile, even after non-compile updates" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          let dbStatus = DbNeedsMigration SchemaChanged
          devStatusReporter.recordEvent $ DbMigrationChecked dbStatus
          devStatusReporter.recordEvent $ InitialCompileSucceeded ["warn 1"]
          devStatusReporter.recordEvent $ ServerStatusChanged $ ServerRunning compileTime
          let expectedStatus =
                initialDevStatus
                  { generatedApp = UpToDate InitialCompile ["warn 1"],
                    server = ServerRunning compileTime,
                    database = Just dbStatus
                  }
          readDevStatusFile waspProjectDir `shouldReturn` Just expectedStatus
          devStatusReporter.claimDevStatus `shouldReturn` Just expectedStatus
          devStatusReporter.claimDevStatus `shouldReturn` Nothing

    it "returns failure DevStatus once and keeps it on disk" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordEvent $ CompileFailed ["warn 2"] ["err 1"]
          let expectedStatus = initialDevStatus {generatedApp = CompilationFailed ["warn 2"] ["err 1"]}
          devStatusReporter.claimDevStatus `shouldReturn` Just expectedStatus
          devStatusReporter.claimDevStatus `shouldReturn` Nothing
          readDevStatusFile waspProjectDir `shouldReturn` Just expectedStatus

    it "doesn't rewrite dev-status.json when claiming" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordEvent $ CompileFailed ["warn 1"] ["err 1"]
          removeDevStatusFile waspProjectDir
          devStatusReporter.claimDevStatus `shouldReturn` Just initialDevStatus {generatedApp = CompilationFailed ["warn 1"] ["err 1"]}
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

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
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith generatedApp serverStatus =
      DevStatus
        { pid = testPid,
          urls = Nothing,
          generatedApp,
          server = serverStatus,
          database = Nothing
        }

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    tryWithProjectLock waspProjectDir $ \case
      Right projectLock -> action projectLock waspProjectDir
      Left _ -> error "Expected to acquire project lock in fresh temp dir"
