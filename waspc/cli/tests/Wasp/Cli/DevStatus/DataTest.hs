module Wasp.Cli.DevStatus.DataTest where

import Test.Hspec
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))

spec_DevStatusData :: Spec
spec_DevStatusData = do
  describe "recordGeneratedAppStatus" $ do
    it "updates generatedApp status" $ do
      let upToDate = recordGeneratedAppStatus UpToDate $ makeInitialDevStatus 42
      upToDate.generatedApp `shouldBe` UpToDate

      let compiling = recordGeneratedAppStatus Compiling upToDate
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordGeneratedAppStatus CompilationFailed compiling
      failed.generatedApp `shouldBe` CompilationFailed
