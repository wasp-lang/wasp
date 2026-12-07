module Wasp.Generator.Valid.PackageJson.Dependencies
  ( dependenciesValidator,
    optionalFeatureNpmDepsValidator, -- Exported for testing.
  )
where

import Data.List (intercalate)
import qualified Data.Map as M
import qualified Wasp.AppSpec as AS
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.ExternalConfig.Npm.PackageJson.DepValidators
  ( DependencyType (..),
    inDependency,
  )
import Wasp.Generator.OptionalFeatureNpmDeps (getUsedOptionalFeaturesWithNpmDeps)
import Wasp.Generator.OptionalFeatureNpmDeps.Common (OptionalFeatureNpmDeps, makeAddNpmDepsCommands)
import qualified Wasp.Generator.OptionalFeatureNpmDeps.Common as OptionalFeatureNpmDeps
import Wasp.Generator.SdkGenerator.Common (sdkPackageName, sdkPackageSpecifier)
import Wasp.Node.PackageManager (defaultPackageManager, showPackageManagerCommand)
import qualified Wasp.Validator as V

dependenciesValidator :: AS.AppSpec -> V.Validator P.PackageJson
dependenciesValidator spec =
  V.all
    [ sdkDepValidator,
      usedOptionalFeaturesNpmDepsValidator
    ]
  where
    -- The user's code and the generated code import the generated SDK as a
    -- package, so the project has to depend on it.
    sdkDepValidator :: V.Validator P.PackageJson
    sdkDepValidator = inDependency Runtime sdkPackageName $ \case
      Just specifier | specifier == sdkPackageSpecifier -> V.success
      _ ->
        V.failure $
          "Your package.json needs the dependency `"
            ++ sdkDependencyEntry
            ++ "`. Add it to \"dependencies\" and run `npm install`."

    sdkDependencyEntry = show sdkPackageName ++ ": " ++ show sdkPackageSpecifier

    usedOptionalFeaturesNpmDepsValidator :: V.Validator P.PackageJson
    usedOptionalFeaturesNpmDepsValidator =
      V.all $
        optionalFeatureNpmDepsValidator (P.peerDependencies $ AS.waspPackageJson spec)
          <$> getUsedOptionalFeaturesWithNpmDeps spec

-- | Checks that the project lists the packages of a feature the app uses. The
-- peer dependencies of \@wasp/wasp already take care of their versions, so it
-- takes them only to say which versions to install.
optionalFeatureNpmDepsValidator :: P.DependenciesMap -> OptionalFeatureNpmDeps -> V.Validator P.PackageJson
optionalFeatureNpmDepsValidator waspPeerDependencies optionalFeatureNpmDeps packageJson
  | null missingDeps && null missingDevDeps = V.success
  | otherwise =
      V.failure $
        "Your app uses "
          ++ OptionalFeatureNpmDeps.featureDescription optionalFeatureNpmDeps
          ++ ", so it needs "
          ++ intercalate ", " (missingDeps ++ missingDevDeps)
          ++ ". Run "
          ++ intercalate " and " (map (\command -> "`" ++ showPackageManagerCommand command ++ "`") addMissingDepsCommands)
          ++ "."
  where
    missingDeps = filter isMissing $ OptionalFeatureNpmDeps.dependencies optionalFeatureNpmDeps
    missingDevDeps = filter isMissing $ OptionalFeatureNpmDeps.devDependencies optionalFeatureNpmDeps

    -- The user may list a package in either field.
    isMissing packageName =
      not $ any (M.member packageName) [P.dependencies packageJson, P.devDependencies packageJson]

    -- TODO(#2262): Use the project's package manager once Wasp supports more than npm.
    addMissingDepsCommands =
      makeAddNpmDepsCommands
        defaultPackageManager
        waspPeerDependencies
        optionalFeatureNpmDeps {OptionalFeatureNpmDeps.dependencies = missingDeps, OptionalFeatureNpmDeps.devDependencies = missingDevDeps}
