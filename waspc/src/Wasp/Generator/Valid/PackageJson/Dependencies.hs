module Wasp.Generator.Valid.PackageJson.Dependencies
  ( dependenciesValidator,
    optionalFeatureNpmDepsValidator, -- Exported for testing.
  )
where

import Data.List (intercalate)
import Data.Map qualified as M
import Wasp.AppSpec qualified as AS
import Wasp.ExternalConfig.Npm.PackageJson qualified as P
import Wasp.Generator.OptionalFeature (getUsedOptionalFeaturesWithNpmDeps)
import Wasp.Generator.OptionalFeature.Common (OptionalFeature, makeAddOptionalFeatureNpmDepsCommands)
import Wasp.Generator.OptionalFeature.Common qualified as OptionalFeature
import Wasp.Node.PackageManager (PackageManager, showPackageManagerCommand)
import Wasp.Validator qualified as V

dependenciesValidator :: AS.AppSpec -> V.Validator P.PackageJson
dependenciesValidator spec =
  V.all $
    optionalFeatureNpmDepsValidator
      spec.packageManager
      spec.waspPackageJson.peerDependencies
      <$> getUsedOptionalFeaturesWithNpmDeps spec

-- | Checks that the project lists the packages of optional features it uses.
optionalFeatureNpmDepsValidator :: PackageManager -> P.DependenciesMap -> OptionalFeature -> V.Validator P.PackageJson
optionalFeatureNpmDepsValidator packageManager waspPeerDependencies optionalFeature packageJson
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
        packageManager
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
