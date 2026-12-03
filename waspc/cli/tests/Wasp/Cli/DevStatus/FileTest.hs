module Wasp.Cli.DevStatus.FileTest where

import qualified StrongPath as SP
import System.Directory (createDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Wasp.Cli.DevStatus.File
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)

spec_DevStatusFile :: Spec
spec_DevStatusFile = do
  describe "readDevStatusFile" $ do
    it "gives Nothing when the file is missing" $
      withWaspProjectDir $ \waspProjectDir ->
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "gives Nothing when the file can't be parsed" $
      withWaspProjectDir $ \waspProjectDir -> do
        writeFile (devStatusFilePath waspProjectDir) "not json"
        readDevStatusFile waspProjectDir `shouldReturn` Nothing
  where
    devStatusFilePath waspProjectDir =
      SP.fromAbsFile $ waspProjectDir SP.</> devStatusFileInWaspProjectDir

withWaspProjectDir :: (SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withWaspProjectDir action =
  withSystemTempDirectory "wasp-dev-status-test" $ \tempDir -> do
    waspProjectDir <- SP.parseAbsDir tempDir
    createDirectory $ SP.fromAbsDir $ waspProjectDir SP.</> dotWaspDirInWaspProjectDir
    action waspProjectDir
