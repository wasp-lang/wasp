module Wasp.Cli.DevStatus.HandleTest where

import Control.Exception (ErrorCall (..), bracket, try)
import qualified StrongPath as SP
import Test.Hspec
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordWatcherEvent)
import Wasp.Cli.DevStatus.File (readDevStatusFile, removeDevStatusFile, writeDevStatusFile)
import Wasp.Cli.DevStatus.Handle (readDevStatus, updateDevStatus, withDevStatusHandle)
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, acquireProjectLock, releaseProjectLock)
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatusHandle :: Spec
spec_DevStatusHandle = do
  describe "withDevStatusHandle" $ do
    it "writes the initial dev status file" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir initialDevStatus $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

    it "removes the file once the action finishes" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        withDevStatusHandle projectLock waspProjectDir initialDevStatus $ \_ -> return ()
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "removes the file when the action throws" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        result <- try $ withDevStatusHandle projectLock waspProjectDir initialDevStatus $ \_ -> error "boom"
        case result of
          Left (ErrorCall _) -> return ()
          Right () -> expectationFailure "Expected action to throw"
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "overwrites a stale dev status file from a previous crashed session" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        let staleStatus = recordWatcherEvent WatchStarted $ makeInitialDevStatus 999
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusHandle projectLock waspProjectDir initialDevStatus $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "updateDevStatus" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir initialDevStatus $ \devStatusHandle -> do
          updateDevStatus devStatusHandle $ recordWatcherEvent WatchStarted
          readDevStatusFile waspProjectDir `shouldReturn` Just (recordWatcherEvent WatchStarted initialDevStatus)

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir initialDevStatus $ \devStatusHandle -> do
          removeDevStatusFile waspProjectDir
          updateDevStatus devStatusHandle id
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "readDevStatus" $ do
    it "returns Nothing when no lock is held, even if a stale status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        readDevStatus waspProjectDir `shouldReturn` Nothing
  where
    initialDevStatus = makeInitialDevStatus 42

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    bracket
      (acquireProjectLock waspProjectDir Nothing)
      (mapM_ releaseProjectLock)
      $ \case
        Right projectLock -> action projectLock waspProjectDir
        Left _ -> error "Expected to acquire project lock in fresh temp dir"
