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
    setCompileSucceeded,
    setGeneratedAppStatus,
    setServerStatus,
    withDevStatusReportingInDir,
    writeDevStatusFile,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, tryWithProjectLock)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus (..))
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
      isServerUpToDate (devStatusWith (UpToDate InitialCompile) $ ServerRunning compileTime) `shouldBe` True
    it "is true for a running server built for the latest compile" $
      isServerUpToDate (devStatusWith (UpToDate $ RecompiledAt compileTime) $ ServerRunning compileTime) `shouldBe` True
    it "is false for a running server built for an older compile" $
      isServerUpToDate (devStatusWith (UpToDate $ RecompiledAt laterCompileTime) $ ServerRunning compileTime) `shouldBe` False
    it "is false while the generated app isn't up to date" $
      isServerUpToDate (devStatusWith Compiling $ ServerRunning compileTime) `shouldBe` False
    it "is false while the server is updating" $
      isServerUpToDate (devStatusWith (UpToDate InitialCompile) ServerUpdating) `shouldBe` False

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
        let staleStatus = setGeneratedAppStatus (UpToDate InitialCompile) $ makeInitialDevStatus 999
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordGeneratedAppStatus" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordGeneratedAppStatus (UpToDate InitialCompile)
          readDevStatusFile waspProjectDir `shouldReturn` Just (setGeneratedAppStatus (UpToDate InitialCompile) initialDevStatus)

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          removeDevStatusFile waspProjectDir
          devStatusReporter.recordGeneratedAppStatus Compiling
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "recordCompileSucceeded" $ do
    it "updates both generatedApp and database in one write" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordCompileSucceeded compileTime DbUpToDate
          readDevStatusFile waspProjectDir `shouldReturn` Just (setCompileSucceeded compileTime DbUpToDate initialDevStatus)

  describe "readDevStatusInDir" $ do
    it "returns the dev status while a dev session is running" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusInDir waspProjectDir `shouldReturn` Just initialDevStatus

    it "returns Nothing when a non-dev project lock is held" $
      withLockedWaspProjectDir $ \_ waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        readDevStatusInDir waspProjectDir `shouldReturn` Nothing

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
