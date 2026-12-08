module Wasp.Generator.OptionalFeature.Common
  ( OptionalFeature (..),
    getAllNpmDepsOfOptionalFeature,
    makeAddOptionalFeatureNpmDepsCommands,
  )
where

import qualified Data.Map as M
import Wasp.AppSpec (AppSpec)
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Node.PackageManager (DependencyType (..), PackageManager, PackageManagerCommand, makeAddPackagesCommand)

-- | A Wasp feature and the npm packages that the user's project must
-- install when the feature is used.
data OptionalFeature = OptionalFeature
  { -- | Completes the sentence "Your app is missing packages for ...".
    description :: String,
    isFeatureUsed :: AppSpec -> Bool,
    dependencies :: [P.PackageName],
    devDependencies :: [P.PackageName]
  }

getAllNpmDepsOfOptionalFeature :: OptionalFeature -> [P.PackageName]
getAllNpmDepsOfOptionalFeature optionalFeature =
  optionalFeature.dependencies ++ optionalFeature.devDependencies

makeAddOptionalFeatureNpmDepsCommands :: PackageManager -> P.DependenciesMap -> OptionalFeature -> [PackageManagerCommand]
makeAddOptionalFeatureNpmDepsCommands packageManager waspPeerDependencies optionalFeature =
  [makeAddNpmDepsCommand RuntimeDependency deps | not (null deps)]
    ++ [makeAddNpmDepsCommand DevelopmentDependency devDeps | not (null devDeps)]
  where
    deps = optionalFeature.dependencies
    devDeps = optionalFeature.devDependencies

    makeAddNpmDepsCommand :: DependencyType -> [String] -> PackageManagerCommand
    makeAddNpmDepsCommand dependencyType =
      makeAddPackagesCommand packageManager dependencyType . map makePackageSpecifier

    makePackageSpecifier :: String -> String
    makePackageSpecifier packageName =
      maybe packageName (\versionRange -> packageName ++ "@" ++ versionRange) $
        M.lookup packageName waspPeerDependencies
