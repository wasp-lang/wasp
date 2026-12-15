module Wasp.ExternalConfig.Npm.PackageJson.DepValidators
  ( DependencyType (..),
    inDependency,
  )
where

import Data.Map qualified as M
import Wasp.ExternalConfig.Npm.PackageJson qualified as P
import Wasp.Validator qualified as V

data DependencyType = Runtime | Development deriving (Show)

-- | Runs the validator on a specific dependency of the given PackageJson
-- record, setting the appropriate path for errors.
inDependency ::
  DependencyType ->
  P.PackageName ->
  V.Validator (Maybe P.PackageVersion) ->
  V.Validator P.PackageJson
inDependency depType pkgName versionValidator =
  V.inField (fieldForDepType depType) $
    V.inField (pkgName, M.lookup pkgName) versionValidator

fieldForDepType :: DependencyType -> (String, P.PackageJson -> P.DependenciesMap)
fieldForDepType Runtime = ("dependencies", P.dependencies)
fieldForDepType Development = ("devDependencies", P.devDependencies)
