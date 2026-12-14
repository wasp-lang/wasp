module Wasp.Cli.DevStatus.HandleTest where

import Control.Exception (ErrorCall (..), bracket, try)
import qualified StrongPath as SP
import Test.Hspec
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus)
import qualified Wasp.Cli.DevStatus.Data as Data
import Wasp.Cli.DevStatus.File (readDevStatusFile, removeDevStatusFile, writeDevStatusFile)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Handle (readDevStatus, recordGeneratedAppStatus, withDevStatusHandle)
import Wasp.Cli.FileSystem (withTempDir)
import qualified Wasp.Cli.ProjectLock.Data as ProjectLock.Data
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

    it "returns Nothing when a non-dev command holds the project lock" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        bracket
          (acquireProjectLock waspProjectDir Nothing)
          (mapM_ releaseProjectLock)
          $ \_ -> readDevStatus waspProjectDir `shouldReturn` Nothing

    it "returns the status when a dev session holds the project lock" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir testPid $ \_ ->
          readDevStatus waspProjectDir `shouldReturn` Just initialDevStatus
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
