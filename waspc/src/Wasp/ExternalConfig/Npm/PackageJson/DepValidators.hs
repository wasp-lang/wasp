module Wasp.ExternalConfig.Npm.PackageJson.DepValidators
  ( DependencyType (..),
    makeRequiredDepValidator,
    makeOptionalDepValidator,
    makeForbiddenDepValidator,
    inDependency,
  )
where

import Data.Map qualified as M
import Wasp.ExternalConfig.Npm.PackageJson qualified as P
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Validator qualified as V

data DependencyType = Runtime | Development deriving (Show)

-- | Validates that a required dependency is present in the correct dependency
-- list with the correct version. It shows an appropriate error message
-- otherwise (with an explicit check for the case when the dependency is present
-- in the opposite list -- runtime deps vs. devDeps).
makeRequiredDepValidator :: DependencyType -> (P.PackageName, P.PackageVersion) -> V.Validator P.PackageJson
makeRequiredDepValidator depType (pkgName, expectedPkgVersion) =
  inOppositeDepList notPresentValidator
    `V.and` withOverride pkgName (inCorrectDepList . correctVersionValidator)
  where
    notPresentValidator :: V.Validator (Maybe P.PackageVersion)
    notPresentValidator Nothing = V.success
    notPresentValidator _ = wrongDepTypeError

    correctVersionValidator :: Bool -> V.Validator (Maybe P.PackageVersion)
    correctVersionValidator isOverridden (Just actualVersion)
      | isOverridden = V.success
      | actualVersion == expectedPkgVersion = V.success
    correctVersionValidator _ _ = incorrectPackageVersionError

    inCorrectDepList :: V.Validator (Maybe P.PackageVersion) -> V.Validator P.PackageJson
    inCorrectDepList = inDependency depType pkgName

    inOppositeDepList :: V.Validator (Maybe P.PackageVersion) -> V.Validator P.PackageJson
    inOppositeDepList = inDependency (oppositeForDepType depType) pkgName

    oppositeForDepType :: DependencyType -> DependencyType
    oppositeForDepType Runtime = Development
    oppositeForDepType Development = Runtime

    wrongDepTypeError =
      V.failure $
        "Wasp requires package "
          ++ styleUserProvidedValue pkgName
          ++ " to be in "
          ++ styleLiteral (fst $ fieldForDepType depType)
          ++ "."

    incorrectPackageVersionError =
      V.failure $
        "Wasp requires package "
          ++ styleUserProvidedValue pkgName
          ++ " with version "
          ++ styleUserProvidedValue expectedPkgVersion
          ++ "."

-- | Validates that an optional dependency is either not present, or present
-- with the correct version.
makeOptionalDepValidator :: DependencyType -> (P.PackageName, P.PackageVersion) -> V.Validator P.PackageJson
makeOptionalDepValidator depType (pkgName, expectedPkgVersion) =
  withOverride pkgName $
    inDependency depType pkgName . optionalVersionValidator
  where
    optionalVersionValidator :: Bool -> V.Validator (Maybe P.PackageVersion)
    optionalVersionValidator isOverridden (Just actualVersion)
      | isOverridden = V.success
      | actualVersion /= expectedPkgVersion = incorrectVersionError
    optionalVersionValidator _ _ = V.success

    incorrectVersionError =
      V.failure $
        "Wasp requires package "
          ++ styleUserProvidedValue pkgName
          ++ " to be version "
          ++ styleUserProvidedValue expectedPkgVersion
          ++ " if present."

makeForbiddenDepValidator :: DependencyType -> P.PackageName -> V.Validator P.PackageJson
makeForbiddenDepValidator depType pkgName =
  inDependency depType pkgName forbiddenValidator
  where
    forbiddenValidator :: V.Validator (Maybe P.PackageVersion)
    forbiddenValidator Nothing = V.success
    forbiddenValidator _ = forbiddenError

    forbiddenError =
      V.failure $
        "Wasp doesn't allow a package named "
          ++ styleUserProvidedValue pkgName
          ++ " to be present in "
          ++ styleLiteral (fst $ fieldForDepType depType)
          ++ "."

withOverride :: P.PackageName -> (Bool -> V.Validator P.PackageJson) -> V.Validator P.PackageJson
withOverride pkgName innerValidator pkgJson =
  innerValidator isOverridden pkgJson
  where
    isOverridden = maybe False (M.member pkgName) $ P.overriddenDeps =<< pkgJson.wasp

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
