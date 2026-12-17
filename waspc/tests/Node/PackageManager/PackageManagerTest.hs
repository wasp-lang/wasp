module Node.PackageManager.PackageManagerTest where

import Test.Hspec
import Wasp.Node.PackageManager.PackageManager (bunPackageManager, npmPackageManager, parsePackageManagerExecutableName, pnpmPackageManager, yarnBerryPackageManager)

{- HLINT ignore spec_Node_PackageManager_PackageManager "Avoid npm and npx" -}

spec_Node_PackageManager_PackageManager :: Spec
spec_Node_PackageManager_PackageManager = do
  describe "parsePackageManagerExecutableName" $ do
    it "reads the executable name of every package manager" $ do
      parsePackageManagerExecutableName "npm" `shouldBe` Just npmPackageManager
      parsePackageManagerExecutableName "pnpm" `shouldBe` Just pnpmPackageManager
      parsePackageManagerExecutableName "yarn" `shouldBe` Just yarnBerryPackageManager
      parsePackageManagerExecutableName "bun" `shouldBe` Just bunPackageManager

    it "returns Nothing for names that aren't exact" $ do
      parsePackageManagerExecutableName "Pnpm" `shouldBe` Nothing
      parsePackageManagerExecutableName " pnpm" `shouldBe` Nothing
      parsePackageManagerExecutableName "pnpm " `shouldBe` Nothing
      parsePackageManagerExecutableName "" `shouldBe` Nothing
