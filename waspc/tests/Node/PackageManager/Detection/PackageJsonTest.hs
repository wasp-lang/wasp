module Node.PackageManager.Detection.PackageJsonTest where

import Data.Aeson (Value, eitherDecode, encode, object, toJSON, (.=))
import Test.Hspec
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Node.PackageManager.Detection.PackageJson (packageManagerFromDevEnginesField, packageManagerFromPackageManagerField)
import Wasp.Node.PackageManager.PackageManager (bunPackageManager, npmPackageManager, pnpmPackageManager, yarnBerryPackageManager)

{- HLINT ignore spec_Node_PackageManager_Detection_PackageJson "Avoid npm and npx" -}

spec_Node_PackageManager_Detection_PackageJson :: Spec
spec_Node_PackageManager_Detection_PackageJson = do
  describe "packageManagerFromPackageManagerField" $ do
    it "reads the name before the version" $ do
      packageManagerField "pnpm@9.12.1+sha512.abc" `shouldBe` Just pnpmPackageManager
      packageManagerField "yarn@4.5.0" `shouldBe` Just yarnBerryPackageManager
      packageManagerField "npm@11.0.0" `shouldBe` Just npmPackageManager
      packageManagerField "bun@1.3.2" `shouldBe` Just bunPackageManager

    it "reads a name without a version" $ do
      packageManagerField "pnpm" `shouldBe` Just pnpmPackageManager
      packageManagerField "pnpm@" `shouldBe` Just pnpmPackageManager

    it "ignores anything after the name" $
      packageManagerField "pnpm@not a version " `shouldBe` Just pnpmPackageManager

    it "returns Nothing for an empty value" $
      packageManagerField "" `shouldBe` Nothing

    it "returns Nothing for values that are almost a package manager spec" $ do
      packageManagerField "@9.0.0" `shouldBe` Nothing
      packageManagerField "9.0.0" `shouldBe` Nothing
      packageManagerField "pnpm/9.0.0" `shouldBe` Nothing
      packageManagerField "pnpm 9.0.0" `shouldBe` Nothing

    it "returns Nothing without the field" $
      packageManagerFromPackageManagerField (packageJson []) `shouldBe` Nothing

  describe "packageManagerFromDevEnginesField" $ do
    it "reads a single package manager" $
      devEnginesField (object ["name" .= ("bun" :: String)]) `shouldBe` Just bunPackageManager

    it "reads the first of several alternatives" $
      devEnginesField (toJSON [object ["name" .= ("pnpm" :: String)], object ["name" .= ("npm" :: String)]])
        `shouldBe` Just pnpmPackageManager

    it "returns Nothing when the name isn't a known package manager" $ do
      devEnginesField (object ["name" .= ("pnpm@10" :: String)]) `shouldBe` Nothing
      devEnginesField (object ["name" .= ("" :: String)]) `shouldBe` Nothing

    it "returns Nothing without alternatives" $
      devEnginesField (toJSON ([] :: [Value])) `shouldBe` Nothing

    it "returns Nothing without the field" $ do
      packageManagerFromDevEnginesField (packageJson []) `shouldBe` Nothing
      packageManagerFromDevEnginesField (packageJson ["devEngines" .= object []]) `shouldBe` Nothing
  where
    packageJson fields = either error id $ eitherDecode $ encode $ object fields :: P.PackageJson
    packageManagerField value = packageManagerFromPackageManagerField $ packageJson ["packageManager" .= (value :: String)]
    devEnginesField packageManager = packageManagerFromDevEnginesField $ packageJson ["devEngines" .= object ["packageManager" .= packageManager]]
