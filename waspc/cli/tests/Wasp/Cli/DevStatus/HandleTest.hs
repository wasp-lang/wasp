module Wasp.Cli.DevStatus.HandleTest where

import Control.Exception (ErrorCall (..), bracket, try)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus)
import Wasp.Cli.DevStatus.Data qualified as Data
import Wasp.Cli.DevStatus.File (readDevStatusFile, removeDevStatusFile, writeDevStatusFile)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Handle (readDevStatus, recordGeneratedAppStatus, withDevStatusHandle)
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Data qualified as ProjectLock.Data
import Wasp.Cli.ProjectLock.Handle (ProjectLock, acquireProjectLock, releaseProjectLock)
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatusHandle :: Spec
spec_DevStatusHandle = do
  describe "withDevStatusHandle" $ do
    it "writes the initial dev status file" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

    it "removes the file once the action finishes" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        withDevStatusHandle projectLock waspProjectDir testPid $ \_ -> return ()
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "removes the file when the action throws" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        result <- try $ withDevStatusHandle projectLock waspProjectDir testPid $ \_ -> error "boom"
        case result of
          Left (ErrorCall _) -> return ()
          Right () -> expectationFailure "Expected action to throw"
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "overwrites a stale dev status file from a previous crashed session" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        let staleStatus = Data.recordGeneratedAppStatus UpToDate $ makeInitialDevStatus 999
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusHandle projectLock waspProjectDir testPid $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordGeneratedAppStatus" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir testPid $ \devStatusHandle -> do
          recordGeneratedAppStatus devStatusHandle UpToDate
          readDevStatusFile waspProjectDir `shouldReturn` Just (Data.recordGeneratedAppStatus UpToDate initialDevStatus)

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir testPid $ \devStatusHandle -> do
          removeDevStatusFile waspProjectDir
          recordGeneratedAppStatus devStatusHandle Compiling
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "readDevStatus" $ do
    it "returns Nothing when no lock is held, even if a stale status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        readDevStatus waspProjectDir `shouldReturn` Nothing
  where
    testPid = 42
    initialDevStatus = makeInitialDevStatus testPid

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    bracket
      (acquireProjectLock waspProjectDir $ Just ProjectLock.Data.Compiling)
      (mapM_ releaseProjectLock)
      $ \case
        Right projectLock -> action projectLock waspProjectDir
        Left _ -> error "Expected to acquire project lock in fresh temp dir"
