module Wasp.Generator.Valid.PackageJson.WaspConfig (waspConfigValidator) where

import Data.Foldable (traverse_)
import Data.Map qualified as M
import Wasp.AppSpec qualified as AS
import Wasp.ExternalConfig.Npm.PackageJson qualified as P
import Wasp.Generator.Valid.PackageJson.Common (DependencySpecification, getAllWaspDependencies)
import Wasp.Util (isBlank)
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Validator qualified as V

waspConfigValidator :: AS.AppSpec -> V.Validator P.PackageJson
waspConfigValidator spec =
  V.inField ("wasp", P.wasp)
    $ V.ifJust
    $ V.all
      [ overriddenDepsValidator spec
      ]

overriddenDepsValidator :: AS.AppSpec -> V.Validator P.WaspConfig
overriddenDepsValidator spec =
  V.inField ("overriddenDeps", P.overriddenDeps)
    $ V.ifJust
    $ forEachDep getValidationForDep
  where
    overridableDeps :: M.Map P.PackageName P.PackageVersion
    overridableDeps = getAllWaspDependencies spec

    getValidationForDep (depName, actualVersion) =
      overriddenVersionValidator
        (depName `M.lookup` overridableDeps)
        actualVersion

    overriddenVersionValidator Nothing _ = unrecognizedDepError
    overriddenVersionValidator (Just expectedVersion) actualVersion
      | isBlank actualVersion = V.failure $ "Wasp requires version " ++ styleLiteral expectedVersion ++ ", but the override has an empty version."
      | actualVersion == expectedVersion = V.success
      | otherwise = incorrectDepVersionError expectedVersion actualVersion

    incorrectDepVersionError expectedVersion actualVersion =
      V.failure $
        "Wasp requires version "
          ++ styleLiteral expectedVersion
          ++ ", but found an override for version "
          ++ styleUserProvidedValue actualVersion
          ++ "."

    unrecognizedDepError =
      V.failure
        "Wasp doesn't require this dependency, so there's no need to override it."

forEachDep :: V.Validator DependencySpecification -> V.Validator P.DependenciesMap
forEachDep depValidator depMap =
  traverse_ validateDep (M.toList depMap)
  where
    validateDep dep@(pkgName, _)
      | isBlank pkgName = V.failure "The name of a dependency can't be empty."
      | otherwise = V.withFieldName pkgName $ depValidator dep
