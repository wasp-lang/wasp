module ExternalConfig.Npm.PackageJson.DepValidatorsTest (spec_PackageJson) where

import qualified Data.Map as M
import Test.Hspec
import Text.Printf (printf)
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.ExternalConfig.Npm.PackageJson.DepValidators
  ( DependencyType (..),
    inDependency,
  )
import qualified Wasp.Validator as V
import Prelude hiding (fail)

spec_PackageJson :: Spec
spec_PackageJson = do
  describe "inDependency" $ do
    itEach "runs validator on dependency version value" $ \depType pkgJson -> do
      inDependency depType "test-pkg" (V.eqJust "1.0.0")
        <-- (pkgJson `withDep` (depType, ("test-pkg", "1.0.0")))
        ~> []

    itEach "passes Nothing when dependency is missing" $ \depType pkgJson -> do
      inDependency depType "missing-pkg" (maybe V.success $ const $ V.failure "Should be Nothing")
        <-- pkgJson
        ~> []

    itEach "sets the correct field path in errors" $ \depType pkgJson -> do
      let fieldName = depTypeToFieldName depType
          alwaysFailValidator = const $ V.failure "test error"
      inDependency depType "test-pkg" alwaysFailValidator
        <-- pkgJson
        ~~> (([fieldName, "test-pkg"] ==) . V.fieldPath)

    it "looks in correct dependency list only" $ do
      let pkgJson =
            emptyPackageJson
              `withDep` (Runtime, ("pkg-a", "1.0.0"))
              `withDep` (Development, ("pkg-b", "2.0.0"))
      inDependency Runtime "pkg-a" (V.eqJust "1.0.0")
        <-- pkgJson
        ~> []
      inDependency Development "pkg-b" (V.eqJust "2.0.0")
        <-- pkgJson
        ~> []

-- | Runs a test for each combination of DependencyType and empty/mock PackageJson
itEach :: String -> (DependencyType -> P.PackageJson -> Expectation) -> SpecWith (Arg (IO ()))
itEach testName fn =
  sequence_
    [ it (printf "%s (%s dep, %s)" testName (show depType) (pkgJsonName :: String)) $
        fn depType pkgJson
    | depType <- [Runtime, Development],
      (pkgJson, pkgJsonName) <-
        [ (mockPackageJson, "mocked package.json"),
          (emptyPackageJson, "empty package.json")
        ]
    ]

mockPackageJson :: P.PackageJson
mockPackageJson =
  emptyPackageJson
    `withDep` (Runtime, ("existing-pkg", "1.0.0"))
    `withDep` (Development, ("existing-dev-pkg", "1.0.0"))

emptyPackageJson :: P.PackageJson
emptyPackageJson =
  P.PackageJson
    { P.name = Just "mock-package",
      P.version = Nothing,
      P.dependencies = M.empty,
      P.devDependencies = M.empty,
      P.peerDependencies = M.empty,
      P.workspaces = Nothing,
      P.packageManager = Nothing,
      P.devEngines = Nothing
    }

withDep :: P.PackageJson -> (DependencyType, (String, String)) -> P.PackageJson
withDep pkgJson (Runtime, (name, version)) =
  pkgJson {P.dependencies = M.insert name version (P.dependencies pkgJson)}
withDep pkgJson (Development, (name, version)) =
  pkgJson {P.devDependencies = M.insert name version (P.devDependencies pkgJson)}

depTypeToFieldName :: DependencyType -> String
depTypeToFieldName Runtime = "dependencies"
depTypeToFieldName Development = "devDependencies"

-- | Checks that the validator produces exactly the expected error messages
(~>) :: V.Validator () -> [String] -> Expectation
validator ~> expectedErrorMessages =
  V.message <$> V.execValidator validator () `shouldBe` expectedErrorMessages

-- | Checks that all the validator errors satisfy a given predicate
(~~>) :: V.Validator () -> (V.ValidationError -> Bool) -> Expectation
validator ~~> f =
  mapM_ (`shouldSatisfy` f) (V.execValidator validator ())

-- | Passes the given input to the `Validator`, and turns it into a `Validator ()`.
-- This way we can use our shorthand operators, which only supply `()`.
(<--) :: V.Validator a -> a -> V.Validator ()
validator <-- value = const $ validator value
