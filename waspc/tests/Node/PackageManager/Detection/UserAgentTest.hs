module Node.PackageManager.Detection.UserAgentTest where

import Test.Hspec
import Wasp.Node.PackageManager.Detection.UserAgent (parseUserAgent)
import Wasp.Node.PackageManager.PackageManager (bunPackageManager, npmPackageManager, pnpmPackageManager, yarnPackageManager)

spec_Node_PackageManager_Detection_UserAgent :: Spec
spec_Node_PackageManager_Detection_UserAgent = do
  describe "parseUserAgent" $ do
    it "reads the package manager the user agent starts with" $ do
      parseUserAgent "npm/10.9.0 node/v22.11.0 darwin arm64 workspaces/false" `shouldBe` Just npmPackageManager
      parseUserAgent "pnpm/9.13.2 npm/? node/v22.11.0 darwin arm64" `shouldBe` Just pnpmPackageManager
      parseUserAgent "yarn/1.22.22 npm/? node/v22.11.0 darwin arm64" `shouldBe` Just yarnPackageManager
      parseUserAgent "bun/1.1.38 npm/? node/v22.6.0 darwin arm64" `shouldBe` Just bunPackageManager

    it "reads a package manager without a version" $ do
      parseUserAgent "pnpm" `shouldBe` Just pnpmPackageManager
      parseUserAgent "pnpm/ node/v22.11.0" `shouldBe` Just pnpmPackageManager
      parseUserAgent "pnpm 9.13.2" `shouldBe` Just pnpmPackageManager

    it "ignores surrounding whitespace" $ do
      parseUserAgent "  pnpm/9.13.2 npm/? node/v22.11.0" `shouldBe` Just pnpmPackageManager
      parseUserAgent "\tbun/1.1.38\n" `shouldBe` Just bunPackageManager

    it "is case-sensitive" $
      parseUserAgent "PNPM/9.13.2" `shouldBe` Nothing

    it "returns Nothing when the user agent doesn't start with a package manager" $ do
      parseUserAgent "node/v22.11.0 pnpm/9.13.2" `shouldBe` Nothing
      parseUserAgent "npminstall/7.0.0 npm/? node/v22.11.0" `shouldBe` Nothing

    it "returns Nothing for an empty value" $ do
      parseUserAgent "" `shouldBe` Nothing
      parseUserAgent "   " `shouldBe` Nothing

    it "returns Nothing for values that are almost a user agent" $ do
      parseUserAgent "/9.13.2 npm/? node/v22.11.0" `shouldBe` Nothing
      parseUserAgent "9.13.2 npm/? node/v22.11.0" `shouldBe` Nothing
      parseUserAgent "\"pnpm/9.13.2 npm/? node/v22.11.0\"" `shouldBe` Nothing
      parseUserAgent "npm_config_user_agent=pnpm/9.13.2" `shouldBe` Nothing
