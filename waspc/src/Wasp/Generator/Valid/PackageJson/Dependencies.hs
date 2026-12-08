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
import Wasp.Generator.OptionalFeature (getUsedOptionalFeaturesWithNpmDeps)
import Wasp.Generator.OptionalFeature.Common (OptionalFeature, makeAddOptionalFeatureNpmDepsCommands)
import qualified Wasp.Generator.OptionalFeature.Common as OptionalFeature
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
    -- User's project must depend on the generated SDK.
    sdkDepValidator :: V.Validator P.PackageJson
    sdkDepValidator = inDependency Runtime sdkPackageName $ \case
      Just specifier | specifier == sdkPackageSpecifier -> V.success
      _ ->
        V.failure $
          "Your package.json needs the dependency `"
            ++ (show sdkPackageName ++ ": " ++ show sdkPackageSpecifier)
            ++ "`. Add it to \"dependencies\" and run `npm install`."

    usedOptionalFeaturesNpmDepsValidator :: V.Validator P.PackageJson
    usedOptionalFeaturesNpmDepsValidator =
      V.all $
        optionalFeatureNpmDepsValidator
          spec.waspPackageJson.peerDependencies
          <$> getUsedOptionalFeaturesWithNpmDeps spec

-- | Checks that the project lists the packages of optional features it uses.
optionalFeatureNpmDepsValidator :: P.DependenciesMap -> OptionalFeature -> V.Validator P.PackageJson
optionalFeatureNpmDepsValidator waspPeerDependencies optionalFeature packageJson
  | null missingDeps && null missingDevDeps = V.success
  | otherwise =
      V.failure $
        "Your app is missing packages for "
          ++ optionalFeature.description
          ++ ". Run "
          ++ intercalate " and " (map (\command -> "`" ++ showPackageManagerCommand command ++ "`") addMissingDepsCommands)
          ++ "."
  where
    addMissingDepsCommands =
      makeAddOptionalFeatureNpmDepsCommands
        -- TODO(#2262): Use the project's package manager once Wasp supports more than npm.
        defaultPackageManager
        waspPeerDependencies
        optionalFeature
          { OptionalFeature.dependencies = missingDeps,
            OptionalFeature.devDependencies = missingDevDeps
          }

    missingDeps = filter isUserMissingDeps optionalFeature.dependencies
    missingDevDeps = filter isUserMissingDeps optionalFeature.devDependencies

    -- TODO: In future, consider checking that dependencies are not installed as devDependecies.
    isUserMissingDeps packageName =
      not $ any (M.member packageName) [packageJson.dependencies, packageJson.devDependencies]
