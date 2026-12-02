module Node.PackageManager.PackageManagerTest where

import Test.Hspec
import Wasp.Node.PackageManager.PackageManager (PackageManager (..), parsePackageManagerName)

{- HLINT ignore spec_Node_PackageManager_PackageManager "Avoid npm and npx" -}

spec_Node_PackageManager_PackageManager :: Spec
spec_Node_PackageManager_PackageManager = do
  describe "parsePackageManagerName" $ do
    it "reads the name of every package manager" $ do
      parsePackageManagerName "npm" `shouldBe` Just Npm
      parsePackageManagerName "pnpm" `shouldBe` Just Pnpm
      parsePackageManagerName "yarn" `shouldBe` Just Yarn
      parsePackageManagerName "bun" `shouldBe` Just Bun

    it "returns Nothing for names that aren't exact" $ do
      parsePackageManagerName "Pnpm" `shouldBe` Nothing
      parsePackageManagerName " pnpm" `shouldBe` Nothing
      parsePackageManagerName "pnpm " `shouldBe` Nothing
      parsePackageManagerName "" `shouldBe` Nothing
