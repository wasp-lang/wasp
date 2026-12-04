module Wasp.Generator.Valid.PackageJson.Dependencies
  ( dependenciesValidator,
    optionalFeatureNpmDepsValidator, -- Exported for testing.
  )
where

import Data.List (intercalate)
import qualified Data.Map as M
import qualified Wasp.AppSpec as AS
import qualified Wasp.ExternalConfig.Npm.Dependency as Npm.Dependency
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Generator.OptionalFeatureNpmDeps (getUsedOptionalFeaturesWithNpmDeps)
import Wasp.Generator.OptionalFeatureNpmDeps.Common (OptionalFeatureNpmDeps, makeAddNpmDepsCommands)
import qualified Wasp.Generator.OptionalFeatureNpmDeps.Common as OptionalFeatureNpmDeps
import Wasp.Node.PackageManager (PackageManager)
import qualified Wasp.Validator as V

dependenciesValidator :: AS.AppSpec -> V.Validator P.PackageJson
dependenciesValidator spec = V.all $ optionalFeatureNpmDepsValidator (AS.packageManager spec) <$> getUsedOptionalFeaturesWithNpmDeps spec

-- | Checks that the project lists the packages of a feature the app uses. The
-- peer dependencies already take care of their versions.
optionalFeatureNpmDepsValidator :: PackageManager -> OptionalFeatureNpmDeps -> V.Validator P.PackageJson
optionalFeatureNpmDepsValidator packageManager optionalFeatureNpmDeps packageJson
  | null missingDeps && null missingDevDeps = V.success
  | otherwise =
      V.failure $
        "Your app uses "
          ++ OptionalFeatureNpmDeps.featureDescription optionalFeatureNpmDeps
          ++ ", so it needs "
          ++ intercalate ", " (Npm.Dependency.name <$> missingDeps ++ missingDevDeps)
          ++ ". Run "
          ++ intercalate " and " (map (\command -> "`" ++ command ++ "`") installCommands)
          ++ "."
  where
    missingDeps = filter isMissing $ OptionalFeatureNpmDeps.dependencies optionalFeatureNpmDeps
    missingDevDeps = filter isMissing $ OptionalFeatureNpmDeps.devDependencies optionalFeatureNpmDeps

    -- The user may list a package in either field.
    isMissing dep =
      not $ any (M.member $ Npm.Dependency.name dep) [P.dependencies packageJson, P.devDependencies packageJson]

    installCommands =
      makeAddNpmDepsCommands
        packageManager
        optionalFeatureNpmDeps {OptionalFeatureNpmDeps.dependencies = missingDeps, OptionalFeatureNpmDeps.devDependencies = missingDevDeps}
