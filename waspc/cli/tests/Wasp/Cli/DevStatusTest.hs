module Wasp.Cli.DevStatusTest where

import Control.Exception (ErrorCall (..), try)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.Cli.DevStatus.Internal
  ( DevStatusReporter (..),
    GeneratedAppStatus (..),
    makeInitialDevStatus,
    readDevStatusFile,
    readDevStatusInDir,
    removeDevStatusFile,
    setGeneratedAppStatus,
    withDevStatusReportingInDir,
    writeDevStatusFile,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, tryWithProjectLock)
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatus :: Spec
spec_DevStatus = do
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
        let staleStatus = setGeneratedAppStatus UpToDate $ makeInitialDevStatus 999
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordGeneratedAppStatus" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          devStatusReporter.recordGeneratedAppStatus UpToDate
          readDevStatusFile waspProjectDir `shouldReturn` Just (setGeneratedAppStatus UpToDate initialDevStatus)

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReportingInDir projectLock waspProjectDir testPid $ \devStatusReporter -> do
          removeDevStatusFile waspProjectDir
          devStatusReporter.recordGeneratedAppStatus Compiling
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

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

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    tryWithProjectLock waspProjectDir $ \case
      Right projectLock -> action projectLock waspProjectDir
      Left _ -> error "Expected to acquire project lock in fresh temp dir"
