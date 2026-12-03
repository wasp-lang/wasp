module Wasp.Cli.DevStatus.HandleTest where

import qualified StrongPath as SP
import System.Directory (createDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordWatcherStatus)
import Wasp.Cli.DevStatus.File (readDevStatusFile)
import Wasp.Cli.DevStatus.Handle (updateDevStatus, withDevStatusHandle)
import Wasp.Cli.ProjectLock.Data (WatcherStatus (..))
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)

spec_DevStatusHandle :: Spec
spec_DevStatusHandle = do
  describe "withDevStatusHandle" $ do
    it "writes the initial dev status file" $
      withWaspProjectDir $ \waspProjectDir ->
        withDevStatusHandle waspProjectDir initialDevStatus $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

    it "removes the file once the action finishes" $
      withWaspProjectDir $ \waspProjectDir -> do
        withDevStatusHandle waspProjectDir initialDevStatus $ \_ -> return ()
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "updateDevStatus" $ do
    it "rewrites the file with the updated dev status" $
      withWaspProjectDir $ \waspProjectDir ->
        withDevStatusHandle waspProjectDir initialDevStatus $ \devStatusHandle -> do
          updateDevStatus devStatusHandle $ recordWatcherStatus UpToDate
          readDevStatusFile waspProjectDir `shouldReturn` Just (recordWatcherStatus UpToDate initialDevStatus)
  where
    initialDevStatus = makeInitialDevStatus 42

withWaspProjectDir :: (SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withWaspProjectDir action =
  withSystemTempDirectory "wasp-dev-status-test" $ \tempDir -> do
    waspProjectDir <- SP.parseAbsDir tempDir
    createDirectory $ SP.fromAbsDir $ waspProjectDir SP.</> dotWaspDirInWaspProjectDir
    action waspProjectDir
