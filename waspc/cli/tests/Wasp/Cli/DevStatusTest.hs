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
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus (..))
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
      isServerUpToDate (devStatusWith (UpToDate InitialCompile) $ ServerRunning compileTime) `shouldBe` True
    it "is true for a running server built for the latest compile" $
      isServerUpToDate (devStatusWith (UpToDate $ RecompiledAt compileTime) $ ServerRunning compileTime) `shouldBe` True
    it "is false for a running server built for an older compile" $
      isServerUpToDate (devStatusWith (UpToDate $ RecompiledAt laterCompileTime) $ ServerRunning compileTime) `shouldBe` False
    it "is false while the generated app isn't up to date" $
      isServerUpToDate (devStatusWith Compiling $ ServerRunning compileTime) `shouldBe` False
    it "is false while the server is updating" $
      isServerUpToDate (devStatusWith (UpToDate InitialCompile) ServerUpdating) `shouldBe` False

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
        let staleStatus = (makeInitialDevStatus 999) {generatedApp = UpToDate InitialCompile}
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordEvent" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordEvent InitialCompileSucceeded
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus {generatedApp = UpToDate InitialCompile}

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          removeDevStatusFile waspProjectDir
          devStatusReporter.recordEvent CompileStarted
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "updates both generatedApp and database in one write on RecompileSucceeded" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordEvent $ RecompileSucceeded compileTime DbUpToDate
          let expectedStatus =
                initialDevStatus
                  { generatedApp = UpToDate $ RecompiledAt compileTime,
                    database = Just DbUpToDate
                  }
          readDevStatusFile waspProjectDir `shouldReturn` Just expectedStatus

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
