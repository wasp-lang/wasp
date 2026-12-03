module Wasp.Cli.ProjectLock.HandleTest where

import qualified StrongPath as SP
import System.Directory (doesPathExist)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Wasp.Cli.ProjectLock.Handle (acquireProjectLock, isProjectLocked, releaseProjectLock)
import Wasp.Project.Common (dotWaspDirInWaspProjectDir)

spec_isProjectLocked :: Spec
spec_isProjectLocked = do
  describe "isProjectLocked" $ do
    it "is False without creating anything when there is no lock file" $
      withSystemTempDirectory "wasp-project-lock-test" $ \tempDir -> do
        waspProjectDir <- SP.parseAbsDir tempDir
        isProjectLocked waspProjectDir `shouldReturn` False
        doesPathExist (SP.fromAbsDir $ waspProjectDir SP.</> dotWaspDirInWaspProjectDir) `shouldReturn` False

    it "is False when nobody holds the lock" $
      withSystemTempDirectory "wasp-project-lock-test" $ \tempDir -> do
        waspProjectDir <- SP.parseAbsDir tempDir
        acquireProjectLock waspProjectDir Nothing >>= either (const $ expectationFailure "Couldn't acquire the lock") releaseProjectLock
        isProjectLocked waspProjectDir `shouldReturn` False
