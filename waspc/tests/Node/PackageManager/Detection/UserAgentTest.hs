module Node.PackageManager.Detection.UserAgentTest where

import Test.Hspec
import Wasp.Node.PackageManager.Detection.UserAgent (parseUserAgent)
import Wasp.Node.PackageManager.PackageManager (PackageManager (..))

{- HLINT ignore spec_Node_PackageManager_Detection_UserAgent "Avoid npm and npx" -}

spec_Node_PackageManager_Detection_UserAgent :: Spec
spec_Node_PackageManager_Detection_UserAgent = do
  describe "parseUserAgent" $ do
    it "reads the package manager the user agent starts with" $ do
      parseUserAgent "npm/10.9.0 node/v22.11.0 darwin arm64 workspaces/false" `shouldBe` Just Npm
      parseUserAgent "pnpm/9.13.2 npm/? node/v22.11.0 darwin arm64" `shouldBe` Just Pnpm
      parseUserAgent "yarn/1.22.22 npm/? node/v22.11.0 darwin arm64" `shouldBe` Just Yarn
      parseUserAgent "bun/1.1.38 npm/? node/v22.6.0 darwin arm64" `shouldBe` Just Bun

    it "reads a package manager without a version" $ do
      parseUserAgent "pnpm" `shouldBe` Just Pnpm
      parseUserAgent "pnpm/ node/v22.11.0" `shouldBe` Just Pnpm
      parseUserAgent "pnpm 9.13.2" `shouldBe` Just Pnpm

    it "ignores surrounding whitespace" $ do
      parseUserAgent "  pnpm/9.13.2 npm/? node/v22.11.0" `shouldBe` Just Pnpm
      parseUserAgent "\tbun/1.1.38\n" `shouldBe` Just Bun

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
