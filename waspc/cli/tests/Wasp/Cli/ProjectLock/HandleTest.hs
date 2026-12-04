module Wasp.Cli.ProjectLock.HandleTest where

import qualified StrongPath as SP
import System.Directory (doesFileExist)
import Test.Hspec
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (isProjectLockHeld, projectLockFileInWaspProjectDir)

spec_ProjectLockHandle :: Spec
spec_ProjectLockHandle = do
  describe "isProjectLockHeld" $ do
    it "is false and creates no lock file when the project was never locked" $
      withTempDir $ \waspProjectDir -> do
        isProjectLockHeld waspProjectDir `shouldReturn` False
        doesFileExist (SP.fromAbsFile $ waspProjectDir SP.</> projectLockFileInWaspProjectDir) `shouldReturn` False
