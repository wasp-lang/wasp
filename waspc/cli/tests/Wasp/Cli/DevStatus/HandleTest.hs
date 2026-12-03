module Wasp.Cli.DevStatus.HandleTest where

import qualified StrongPath as SP
import System.Directory (createDirectory)
import Test.Hspec
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordWatcherEvent)
import Wasp.Cli.DevStatus.File (readDevStatusFile, removeDevStatusFile)
import Wasp.Cli.DevStatus.Handle (updateDevStatus, withDevStatusHandle)
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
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
          updateDevStatus devStatusHandle $ recordWatcherEvent WatchStarted
          readDevStatusFile waspProjectDir `shouldReturn` Just (recordWatcherEvent WatchStarted initialDevStatus)

    it "doesn't rewrite the file when the dev status doesn't change" $
      withWaspProjectDir $ \waspProjectDir ->
        withDevStatusHandle waspProjectDir initialDevStatus $ \devStatusHandle -> do
          removeDevStatusFile waspProjectDir
          updateDevStatus devStatusHandle id
          readDevStatusFile waspProjectDir `shouldReturn` Nothing
  where
    initialDevStatus = makeInitialDevStatus 42

withWaspProjectDir :: (SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withWaspProjectDir action =
  withTempDir $ \waspProjectDir -> do
    createDirectory $ SP.fromAbsDir $ waspProjectDir SP.</> dotWaspDirInWaspProjectDir
    action waspProjectDir
