module Wasp.Generator.OptionalFeatureNpmDeps.Common
  ( OptionalFeatureNpmDeps (..),
    getAllNpmDepsOfOptionalFeature,
    makeAddNpmDepsCommands,
  )
where

import Wasp.AppSpec (AppSpec)
import qualified Wasp.ExternalConfig.Npm.Dependency as Npm.Dependency
import Wasp.Node.PackageManager (DependencyType (..), PackageManager, PackageManagerCommand, makeAddPackagesCommand)

-- | A Wasp feature and the npm packages that the generated code imports only
-- when the app uses it.
data OptionalFeatureNpmDeps = OptionalFeatureNpmDeps
  { -- | Completes the sentence "Your app uses ...".
    featureDescription :: String,
    isFeatureUsed :: AppSpec -> Bool,
    dependencies :: [Npm.Dependency.Dependency],
    devDependencies :: [Npm.Dependency.Dependency]
  }

getAllNpmDepsOfOptionalFeature :: OptionalFeatureNpmDeps -> [Npm.Dependency.Dependency]
getAllNpmDepsOfOptionalFeature optionalFeatureNpmDeps = dependencies optionalFeatureNpmDeps ++ devDependencies optionalFeatureNpmDeps

makeAddNpmDepsCommands :: PackageManager -> OptionalFeatureNpmDeps -> [PackageManagerCommand]
makeAddNpmDepsCommands packageManager optionalFeatureNpmDeps =
  [makeAddNpmDepsCommand RuntimeDependency deps | not (null deps)]
    ++ [makeAddNpmDepsCommand DevelopmentDependency devDeps | not (null devDeps)]
  where
    deps = dependencies optionalFeatureNpmDeps
    devDeps = devDependencies optionalFeatureNpmDeps

    makeAddNpmDepsCommand dependencyType = makeAddPackagesCommand packageManager dependencyType . map makePackageSpecifier

    -- Some shells treat the `^` of a version range specially, so we quote it.
    makePackageSpecifier dep = "\"" ++ Npm.Dependency.name dep ++ "@" ++ Npm.Dependency.version dep ++ "\""
