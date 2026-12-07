module Wasp.Cli.DevStatus.HandleTest where

import Control.Exception (ErrorCall (..), try)
import qualified StrongPath as SP
import Test.Hspec
import Wasp.Cli.DevStatus.Data (makeInitialDevStatusState, recordWatcherEvent, toDevStatus)
import Wasp.Cli.DevStatus.File (readDevStatusFile, removeDevStatusFile, writeDevStatusFile)
import Wasp.Cli.DevStatus.Handle (readDevStatus, updateDevStatus, withDevStatusHandle)
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, withProjectLock)
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatusHandle :: Spec
spec_DevStatusHandle = do
  describe "withDevStatusHandle" $ do
    it "writes the initial dev status file" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir initialDevStatusState $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just (toDevStatus initialDevStatusState)

    it "removes the file once the action finishes" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        withDevStatusHandle projectLock waspProjectDir initialDevStatusState $ \_ -> return ()
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "removes the file when the action throws" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        result <- try $ withDevStatusHandle projectLock waspProjectDir initialDevStatusState $ \_ -> error "boom"
        case result of
          Left (ErrorCall _) -> return ()
          Right () -> expectationFailure "Expected action to throw"
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "overwrites a stale dev status file from a previous crashed session" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        let staleStatus = toDevStatus $ recordWatcherEvent WatchStarted $ makeInitialDevStatusState 999
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusHandle projectLock waspProjectDir initialDevStatusState $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just (toDevStatus initialDevStatusState)

  describe "updateDevStatus" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir initialDevStatusState $ \devStatusHandle -> do
          updateDevStatus devStatusHandle $ recordWatcherEvent WatchStarted
          readDevStatusFile waspProjectDir `shouldReturn` Just (toDevStatus $ recordWatcherEvent WatchStarted initialDevStatusState)

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusHandle projectLock waspProjectDir initialDevStatusState $ \devStatusHandle -> do
          removeDevStatusFile waspProjectDir
          updateDevStatus devStatusHandle id
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "readDevStatus" $ do
    it "returns Nothing when no lock is held, even if a stale status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir $ toDevStatus initialDevStatusState
        readDevStatus waspProjectDir `shouldReturn` Nothing
  where
    initialDevStatusState = makeInitialDevStatusState 42

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    withProjectLock waspProjectDir $ \case
      Right projectLock -> action projectLock waspProjectDir
      Left _ -> error "Expected to acquire project lock in fresh temp dir"
