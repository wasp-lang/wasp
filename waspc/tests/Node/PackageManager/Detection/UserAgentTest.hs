module Node.PackageManager.Detection.UserAgentTest where

import Test.Hspec
import Wasp.Node.PackageManager.Detection.UserAgent (parseUserAgentPackageManager)
import Wasp.Node.PackageManager.PackageManager (bunPackageManager, npmPackageManager, pnpmPackageManager, yarnBerryPackageManager)

spec_Node_PackageManager_Detection_UserAgent :: Spec
spec_Node_PackageManager_Detection_UserAgent = do
  describe "parseUserAgentPackageManager" $ do
    it "reads the package manager the user agent starts with" $ do
      parseUserAgentPackageManager "npm/10.9.0 node/v22.11.0 darwin arm64 workspaces/false" `shouldBe` Just npmPackageManager
      parseUserAgentPackageManager "pnpm/9.13.2 npm/? node/v22.11.0 darwin arm64" `shouldBe` Just pnpmPackageManager
      parseUserAgentPackageManager "yarn/1.22.22 npm/? node/v22.11.0 darwin arm64" `shouldBe` Just yarnBerryPackageManager
      parseUserAgentPackageManager "bun/1.1.38 npm/? node/v22.6.0 darwin arm64" `shouldBe` Just bunPackageManager

    it "reads a package manager without a version" $ do
      parseUserAgentPackageManager "pnpm" `shouldBe` Just pnpmPackageManager
      parseUserAgentPackageManager "pnpm/ node/v22.11.0" `shouldBe` Just pnpmPackageManager
      parseUserAgentPackageManager "pnpm 9.13.2" `shouldBe` Just pnpmPackageManager

    it "ignores surrounding whitespace" $ do
      parseUserAgentPackageManager "  pnpm/9.13.2 npm/? node/v22.11.0" `shouldBe` Just pnpmPackageManager
      parseUserAgentPackageManager "\tbun/1.1.38\n" `shouldBe` Just bunPackageManager

    it "is case-sensitive" $
      parseUserAgentPackageManager "PNPM/9.13.2" `shouldBe` Nothing

    it "returns Nothing when the user agent doesn't start with a package manager" $ do
      parseUserAgentPackageManager "node/v22.11.0 pnpm/9.13.2" `shouldBe` Nothing
      parseUserAgentPackageManager "npminstall/7.0.0 npm/? node/v22.11.0" `shouldBe` Nothing

    it "returns Nothing for an empty value" $ do
      parseUserAgentPackageManager "" `shouldBe` Nothing
      parseUserAgentPackageManager "   " `shouldBe` Nothing

    it "returns Nothing for values that are almost a user agent" $ do
      parseUserAgentPackageManager "/9.13.2 npm/? node/v22.11.0" `shouldBe` Nothing
      parseUserAgentPackageManager "9.13.2 npm/? node/v22.11.0" `shouldBe` Nothing
      parseUserAgentPackageManager "\"pnpm/9.13.2 npm/? node/v22.11.0\"" `shouldBe` Nothing
      parseUserAgentPackageManager "npm_config_user_agent=pnpm/9.13.2" `shouldBe` Nothing
