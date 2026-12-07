module Wasp.Generator.OptionalFeatureNpmDeps.Common
  ( OptionalFeatureNpmDeps (..),
    getAllNpmDepsOfOptionalFeature,
    makeAddNpmDepsCommands,
  )
where

import qualified Data.Map as M
import Wasp.AppSpec (AppSpec)
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Node.PackageManager (DependencyType (..), PackageManager, PackageManagerCommand, makeAddPackagesCommand)

-- | A Wasp feature and the npm packages that the generated code imports only
-- when the app uses it. Their versions are the optional peer dependencies of
-- \@wasp/wasp.
data OptionalFeatureNpmDeps = OptionalFeatureNpmDeps
  { -- | Completes the sentence "Your app uses ...".
    featureDescription :: String,
    isFeatureUsed :: AppSpec -> Bool,
    dependencies :: [P.PackageName],
    devDependencies :: [P.PackageName]
  }

getAllNpmDepsOfOptionalFeature :: OptionalFeatureNpmDeps -> [P.PackageName]
getAllNpmDepsOfOptionalFeature optionalFeatureNpmDeps = dependencies optionalFeatureNpmDeps ++ devDependencies optionalFeatureNpmDeps

makeAddNpmDepsCommands :: PackageManager -> P.DependenciesMap -> OptionalFeatureNpmDeps -> [PackageManagerCommand]
makeAddNpmDepsCommands packageManager waspPeerDependencies optionalFeatureNpmDeps =
  [makeAddNpmDepsCommand RuntimeDependency deps | not (null deps)]
    ++ [makeAddNpmDepsCommand DevelopmentDependency devDeps | not (null devDeps)]
  where
    deps = dependencies optionalFeatureNpmDeps
    devDeps = devDependencies optionalFeatureNpmDeps

    makeAddNpmDepsCommand dependencyType = makeAddPackagesCommand packageManager dependencyType . map makePackageSpecifier

    makePackageSpecifier packageName =
      maybe packageName (\versionRange -> packageName ++ "@" ++ versionRange) $ M.lookup packageName waspPeerDependencies
