module Wasp.Cli.DevStatusTest where

import Control.Exception (ErrorCall (..), try)
import Data.Aeson qualified as Aeson
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import StrongPath qualified as SP
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.DevStatus.Internal
  ( CompileVersion (..),
    DevStatusReporter (..),
    GeneratedAppStatus (..),
    isServerUpToDate,
    makeInitialDevStatus,
    readDevStatusFile,
    readDevStatusInDir,
    removeDevStatusFile,
    setCompileFailed,
    setDbMigrationStatus,
    setGeneratedAppStatus,
    setInitialCompileSucceeded,
    setRecompileSucceeded,
    setServerStatus,
    withDevStatusReportingInDir,
    writeDevStatusFile,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, tryWithProjectLock)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatus :: Spec
spec_DevStatus = do
  describe "DevStatus JSON roundtrip" $
    mapM_
      ( \serverStatus -> it (show serverStatus) $ do
          let devStatus = setServerStatus serverStatus initialDevStatus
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
        let staleStatus = setGeneratedAppStatus (UpToDate InitialCompile []) $ makeInitialDevStatus 999
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordCompileStarted" $ do
    it "doesn't rewrite the file when already Compiling" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          removeDevStatusFile waspProjectDir
          devStatusReporter.recordCompileStarted
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "recordRecompileSucceeded" $ do
    it "updates generatedApp and database in one write" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordRecompileSucceeded compileTime ["warn 1"] DbUpToDate
          readDevStatusFile waspProjectDir `shouldReturn` Just (setRecompileSucceeded compileTime ["warn 1"] DbUpToDate initialDevStatus)

  describe "claimDevStatus" $ do
    it "returns Nothing before any compile result is recorded" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter ->
          devStatusReporter.claimDevStatus `shouldReturn` Nothing

    it "returns DevStatus once after initial compile, even after non-compile updates" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          let dbStatus = DbNeedsMigration SchemaChanged
          devStatusReporter.recordDbMigrationStatus dbStatus
          devStatusReporter.recordInitialCompileSucceeded ["warn 1"]
          devStatusReporter.recordServerStatus $ ServerRunning compileTime
          let expectedStatus =
                setServerStatus (ServerRunning compileTime)
                  $ setInitialCompileSucceeded ["warn 1"]
                  $ setDbMigrationStatus dbStatus initialDevStatus
          readDevStatusFile waspProjectDir `shouldReturn` Just expectedStatus
          devStatusReporter.claimDevStatus `shouldReturn` Just expectedStatus
          devStatusReporter.claimDevStatus `shouldReturn` Nothing

    it "returns failure DevStatus once and keeps it on disk" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordCompileFailed ["warn 2"] ["err 1"]
          let expectedStatus = setCompileFailed ["warn 2"] ["err 1"] initialDevStatus
          devStatusReporter.claimDevStatus `shouldReturn` Just expectedStatus
          devStatusReporter.claimDevStatus `shouldReturn` Nothing
          readDevStatusFile waspProjectDir `shouldReturn` Just expectedStatus

    it "doesn't rewrite dev-status.json when claiming" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordCompileFailed ["warn 1"] ["err 1"]
          removeDevStatusFile waspProjectDir
          devStatusReporter.claimDevStatus `shouldReturn` Just (setCompileFailed ["warn 1"] ["err 1"] initialDevStatus)
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "readDevStatusInDir" $ do
    it "returns Nothing when no lock is held, even if a stale status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        readDevStatusInDir waspProjectDir `shouldReturn` Nothing
  where
    testPid = 42
    initialDevStatus = makeInitialDevStatus testPid
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith generatedApp serverStatus =
      setServerStatus serverStatus $ setGeneratedAppStatus generatedApp initialDevStatus

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    tryWithProjectLock waspProjectDir $ \case
      Right projectLock -> action projectLock waspProjectDir
      Left _ -> error "Expected to acquire project lock in fresh temp dir"
