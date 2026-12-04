module Generator.WaspNpmPackageJsonTest where

import Data.Aeson ((.!=), (.:), (.:?))
import qualified Data.Aeson as Aeson
import Data.List (isPrefixOf, sort)
import qualified Data.Map as M
import Test.Hspec
import qualified Wasp.ExternalConfig.Npm.Dependency as Npm.Dependency
import Wasp.Generator.OptionalFeatureNpmDeps (allOptionalFeaturesNpmDeps)

spec_waspNpmPackageJson :: Spec
spec_waspNpmPackageJson = do
  describe "packages/wasp/package.json" $ do
    -- A third-party package must not be a regular dependency. npm can nest it
    -- under node_modules/@wasp/wasp, where the generated code and the user's
    -- code don't find it. It goes into the peer dependencies of @wasp/server,
    -- @wasp/client or @wasp/sdk.
    it "has only @wasp packages as regular dependencies" $ do
      packageJson <- readWaspNpmPackageJson
      M.keys (dependencies packageJson) `shouldSatisfy` all isWaspPackage

    -- npm checks the versions of the packages that a feature needs, and
    -- waspc tells the user to install them at these versions.
    it "lists the packages of every feature as optional peer dependencies" $ do
      packageJson <- readWaspNpmPackageJson
      let optionalPeerDeps = M.restrictKeys (peerDependencies packageJson) (M.keysSet $ M.filter optional $ peerDependenciesMeta packageJson)
      -- The other optional peer dependencies are the Wasp packages that a
      -- project adds on its own, like @wasp/test-utils.
      let optionalFeaturePeerDeps = M.filterWithKey (\name _ -> not $ isWaspPackage name) optionalPeerDeps
      sort (M.toList optionalFeaturePeerDeps) `shouldBe` sort (toNameAndVersion <$> allOptionalFeaturesNpmDeps)
  where
    toNameAndVersion :: Npm.Dependency.Dependency -> (String, String)
    toNameAndVersion dep = (Npm.Dependency.name dep, Npm.Dependency.version dep)

    isWaspPackage :: String -> Bool
    isWaspPackage = ("@wasp/" `isPrefixOf`)

    readWaspNpmPackageJson :: IO WaspNpmPackageJson
    readWaspNpmPackageJson =
      either (error . ("Couldn't parse packages/wasp/package.json: " ++)) return
        =<< Aeson.eitherDecodeFileStrict' waspNpmPackageJsonPath

    -- Tests run with waspc/ as the working directory.
    waspNpmPackageJsonPath = "../packages/wasp/package.json"

data WaspNpmPackageJson = WaspNpmPackageJson
  { dependencies :: M.Map String String,
    peerDependencies :: M.Map String String,
    peerDependenciesMeta :: M.Map String PeerDependencyMeta
  }

instance Aeson.FromJSON WaspNpmPackageJson where
  parseJSON = Aeson.withObject "WaspNpmPackageJson" $ \v ->
    WaspNpmPackageJson
      <$> v .: "dependencies"
      <*> v .: "peerDependencies"
      <*> v .:? "peerDependenciesMeta" .!= M.empty

newtype PeerDependencyMeta = PeerDependencyMeta {optional :: Bool}

instance Aeson.FromJSON PeerDependencyMeta where
  parseJSON = Aeson.withObject "PeerDependencyMeta" $ \v ->
    PeerDependencyMeta <$> v .:? "optional" .!= False
