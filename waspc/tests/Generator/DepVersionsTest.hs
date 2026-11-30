module Generator.DepVersionsTest where

import Test.Hspec
import Wasp.Generator.DepVersions (nodeTypesVersionRange)
import Wasp.Node.Version (oldestWaspSupportedNodeVersion)
import qualified Wasp.SemanticVersion as SV

spec_DepVersions :: Spec
spec_DepVersions =
  describe "nodeTypesVersionRange" $ do
    it "has the same major version as Wasp's lowest supported Node version" $ do
      let lowestNodeTypesVersion = SV.versionFromBound $ fst $ SV.versionBounds nodeTypesVersionRange
      (.major) <$> lowestNodeTypesVersion `shouldBe` Just oldestWaspSupportedNodeVersion.major
