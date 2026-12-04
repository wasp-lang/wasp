module Wasp.Generator.OptionalFeatureNpmDeps.Common
  ( OptionalFeatureNpmDeps (..),
    getAllNpmDepsOfOptionalFeature,
    makeAddNpmDepsCommands,
  )
where

import Wasp.AppSpec (AppSpec)
import qualified Wasp.ExternalConfig.Npm.Dependency as Npm.Dependency
import Wasp.Node.PackageManager.Command (DependencyType (..), makeAddPackagesCommand, showPackageManagerCommand)
import Wasp.Node.PackageManager.PackageManager (PackageManager)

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

-- | The commands that add the feature's packages to the project.
makeAddNpmDepsCommands :: PackageManager -> OptionalFeatureNpmDeps -> [String]
makeAddNpmDepsCommands packageManager optionalFeatureNpmDeps =
  [makeAddDepsCommand RuntimeDependency deps | not (null deps)]
    ++ [makeAddDepsCommand DevelopmentDependency devDeps | not (null devDeps)]
  where
    deps = dependencies optionalFeatureNpmDeps
    devDeps = devDependencies optionalFeatureNpmDeps

    makeAddDepsCommand :: DependencyType -> [Npm.Dependency.Dependency] -> String
    makeAddDepsCommand dependencyType = showPackageManagerCommand . makeAddPackagesCommand packageManager dependencyType . map makePackageSpecifier

    -- Some shells treat the `^` of a version range specially, so we quote it.
    makePackageSpecifier dep = "\"" ++ Npm.Dependency.name dep ++ "@" ++ Npm.Dependency.version dep ++ "\""
