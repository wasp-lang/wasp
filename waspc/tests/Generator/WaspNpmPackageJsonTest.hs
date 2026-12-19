module Generator.WaspNpmPackageJsonTest where

import Data.Aeson qualified as Aeson
import Data.List (isPrefixOf)
import Data.Map qualified as M
import Test.Hspec
import Wasp.ExternalConfig.Npm.PackageJson qualified as P

spec_waspNpmPackageJson :: Spec
spec_waspNpmPackageJson = do
  describe "packages/wasp/package.json" $ do
    -- A third-party package must not be a regular dependency. npm can nest it
    -- under node_modules/@wasp/wasp, where the generated code and the user's
    -- code don't find it. It goes into the peer dependencies of @wasp/server,
    -- @wasp/client or @wasp/sdk-core.
    it "has only @wasp packages as regular dependencies" $ do
      packageJson <- readWaspNpmPackageJson
      M.keys (P.dependencies packageJson) `shouldSatisfy` all ("@wasp/" `isPrefixOf`)
  where
    readWaspNpmPackageJson :: IO P.PackageJson
    readWaspNpmPackageJson =
      either (error . ("Couldn't parse packages/wasp/package.json: " ++)) return
        =<< Aeson.eitherDecodeFileStrict' waspNpmPackageJsonPath

    -- Tests run with waspc/ as the working directory.
    waspNpmPackageJsonPath = "../packages/wasp/package.json"
