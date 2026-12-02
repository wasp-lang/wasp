module ExternalConfig.Npm.PackageJsonTest where

import Data.Aeson (eitherDecodeStrict)
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import NeatInterpolation (trimming)
import Test.Hspec
import qualified Wasp.ExternalConfig.Npm.PackageJson as P

{- HLINT ignore spec_ExternalConfig_Npm_PackageJson "Avoid npm and npx" -}

spec_ExternalConfig_Npm_PackageJson :: Spec
spec_ExternalConfig_Npm_PackageJson = do
  describe "parsing" $ do
    it "parses an empty object, since every field is optional" $ do
      packageJson <- parse "{}"
      packageJson.name `shouldBe` Nothing
      packageJson.workspaces `shouldBe` Nothing
      packageJson.packageManager `shouldBe` Nothing
      packageJson.devEngines `shouldBe` Nothing

    it "ignores fields it doesn't know" $
      ((.name) <$> parse [trimming|{ "exports": { ".": "./index.js" }, "author": 1 }|]) `shouldReturn` Nothing

    it "fails when the package.json isn't an object" $
      parseError "[]" `shouldSatisfy` mentions "$"

    it "fails with the path to a wrongly typed field" $ do
      parseError [trimming|{ "name": 1 }|] `shouldSatisfy` mentions "$.name"
      parseError [trimming|{ "dependencies": { "react": 18 } }|] `shouldSatisfy` mentions "$.dependencies.react"
      parseError [trimming|{ "packageManager": 9 }|] `shouldSatisfy` mentions "$.packageManager"

  describe "workspaces" $ do
    it "parses the array form" $ do
      (P.workspaces <$> parse [trimming|{ "workspaces": ["apps/*"] }|])
        `shouldReturn` Just (P.WorkspacesArray ["apps/*"])
      (P.workspaces <$> parse [trimming|{ "workspaces": [] }|])
        `shouldReturn` Just (P.WorkspacesArray [])

    it "parses the object form" $ do
      (P.workspaces <$> parse [trimming|{ "workspaces": { "packages": ["apps/*"], "nohoist": ["**"] } }|])
        `shouldReturn` Just (P.WorkspacesObject ["apps/*"])
      (P.workspaces <$> parse [trimming|{ "workspaces": {} }|])
        `shouldReturn` Just (P.WorkspacesObject [])

    it "gives the globs of both forms" $ do
      P.getWorkspaceGlobs (P.WorkspacesArray ["apps/*"]) `shouldBe` ["apps/*"]
      P.getWorkspaceGlobs (P.WorkspacesObject ["apps/*"]) `shouldBe` ["apps/*"]

    it "fails on other values" $ do
      parseError [trimming|{ "workspaces": "apps/*" }|] `shouldSatisfy` mentions "$.workspaces"
      parseError [trimming|{ "workspaces": [1] }|] `shouldSatisfy` mentions "$.workspaces"

  describe "devEngines" $ do
    it "parses one package manager" $
      (P.devEngines <$> parse [trimming|{ "devEngines": { "packageManager": { "name": "pnpm", "version": "^10", "onFail": "warn" } } }|])
        `shouldReturn` Just (P.DevEngines [P.DevEnginePackageManager "pnpm"])

    it "parses a list of alternatives in order" $
      (P.devEngines <$> parse [trimming|{ "devEngines": { "packageManager": [{ "name": "yarn" }, { "name": "npm" }] } }|])
        `shouldReturn` Just (P.DevEngines [P.DevEnginePackageManager "yarn", P.DevEnginePackageManager "npm"])

    it "parses devEngines without a package manager" $
      (P.devEngines <$> parse [trimming|{ "devEngines": { "runtime": { "name": "node" } } }|])
        `shouldReturn` Just (P.DevEngines [])

    it "fails with the path to a wrongly shaped package manager" $ do
      parseError [trimming|{ "devEngines": { "packageManager": "pnpm" } }|] `shouldSatisfy` mentions "$.devEngines.packageManager"
      parseError [trimming|{ "devEngines": { "packageManager": [{ "name": "pnpm" }, "npm"] } }|] `shouldSatisfy` mentions "$.devEngines.packageManager[1]"
      parseError [trimming|{ "devEngines": { "packageManager": {} } }|] `shouldSatisfy` mentions "$.devEngines.packageManager"
      parseError [trimming|{ "devEngines": "pnpm" }|] `shouldSatisfy` mentions "$.devEngines"
  where
    decode :: Text -> Either String P.PackageJson
    decode = eitherDecodeStrict . encodeUtf8

    parse json = either (fail . ("Expected a package.json, got: " ++)) return $ decode json

    parseError json = either id (error . ("Expected a parse error, got: " ++) . show) $ decode json

    mentions = isInfixOf
