module Wasp.Project.ExternalConfig.PackageJson
  ( parseAndValidateUserPackageJson,
    findUserPackageJsonFile,
    validatePackageJsonForProject,
  )
where

import Control.Monad.Except (ExceptT (ExceptT), liftEither, runExceptT, withExceptT)
import Data.Either.Extra (maybeToEither)
import Data.Maybe (isJust)
import StrongPath (Abs, Dir, File, Path', toFilePath)
import Validation (Validation, eitherToValidation)
import Wasp.ExternalConfig.Npm.PackageJson (PackageJson, parsePackageJsonFile)
import Wasp.ExternalConfig.Npm.PackageJson.DepValidators
  ( DependencyType (Development),
    makeRequiredDepValidator,
  )
import Wasp.Node.Version qualified as NodeVersion
import Wasp.Problem (problem)
import Wasp.Project.Common
  ( CompileError,
    TsConfigPaths (..),
    UserPackageJsonFile,
    WaspProjectDir,
    findFileInWaspProjectDir,
    userPackageJsonInWaspProjectDir,
  )
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Validator qualified as WaspV

parseAndValidateUserPackageJson :: Path' Abs (Dir WaspProjectDir) -> TsConfigPaths -> IO (Validation [CompileError] PackageJson)
parseAndValidateUserPackageJson waspDir tsConfigPaths = fmap eitherToValidation . runExceptT $ do
  packageJsonFile <- withExceptT (\err -> [problem err]) $ ExceptT userPackageJsonFileOrError
  packageJson <- withExceptT (\err -> [problem err]) $ ExceptT $ parsePackageJsonFile packageJsonFile
  case validatePackageJsonForProject tsConfigPaths packageJson of
    [] -> return packageJson
    errors -> liftEither $ Left errors
  where
    userPackageJsonFileOrError = maybeToEither fileNotFoundMessage <$> findUserPackageJsonFile waspDir
    fileNotFoundMessage = "Couldn't find the " ++ styleLiteral "package.json" ++ " file in the " ++ styleUserProvidedValue (toFilePath waspDir) ++ " directory."

findUserPackageJsonFile :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe (Path' Abs (File UserPackageJsonFile)))
findUserPackageJsonFile waspProjectDir = findFileInWaspProjectDir waspProjectDir userPackageJsonInWaspProjectDir

validatePackageJsonForProject :: TsConfigPaths -> PackageJson -> [CompileError]
validatePackageJsonForProject tsConfigPaths packageJson =
  problem . show <$> WaspV.execValidator (packageJsonValidator tsConfigPaths) packageJson

packageJsonValidator :: TsConfigPaths -> WaspV.Validator PackageJson
packageJsonValidator tsConfigPaths =
  WaspV.withFileName "package.json" $
    WaspV.all [waspTsPackageJsonValidator tsConfigPaths]

waspTsPackageJsonValidator :: TsConfigPaths -> WaspV.Validator PackageJson
waspTsPackageJsonValidator tsConfigPaths
  -- We require @types/node only for Wasp TS projects.
  | isWaspTsProject tsConfigPaths = nodeTypesInDevDependenciesValidator
  | otherwise = const WaspV.success
  where
    isWaspTsProject = isJust . waspTsConfig

nodeTypesInDevDependenciesValidator :: WaspV.Validator PackageJson
nodeTypesInDevDependenciesValidator = makeRequiredDepValidator Development ("@types/node", requiredNodeTypesVersion)
  where
    requiredNodeTypesVersion = show $ NodeVersion.nodeTypesVersionRangeMatchingNodeMajor NodeVersion.oldestWaspSupportedNodeVersion
