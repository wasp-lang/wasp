module Wasp.Project.ExternalConfig
  ( parseAndValidateExternalConfigs,
    ExternalConfigs (..),
  )
where

import Control.Arrow (left)
import Data.Bifunctor (first)
import Data.Either (fromRight)
import StrongPath (Abs, Dir, Path')
import Validation (Validation, eitherToValidation, validationToEither)
import Wasp.ExternalConfig.Npm.PackageJson (PackageJson)
import Wasp.Node.PackageManager (PackageManager, defaultPackageManager, detectProjectPackageManager, getUnsupportedPackageManagerErrorMessage)
import Wasp.Project.Common
  ( CompileError,
    TsConfigPaths (..),
    WaspProjectDir,
  )
import Wasp.Project.ExternalConfig.PackageJson (parseUserPackageJson)
import Wasp.Project.ExternalConfig.RootTsConfig (parseAndValidateRootTsConfig)
import Wasp.Project.ExternalConfig.SrcTsConfig (parseAndValidateSrcTsConfig)
import Wasp.Project.ExternalConfig.ViteConfig (validateViteConfig)
import Wasp.Project.ExternalConfig.WaspTsConfig (parseAndValidateWaspTsConfig)
import Wasp.Project.WaspNpmPackage (describeInstalledWaspNpmPackageError, readInstalledWaspNpmPackageJson)

data ExternalConfigs = ExternalConfigs
  { userPackageJson :: PackageJson,
    waspPackageJson :: PackageJson,
    packageManager :: PackageManager
  }
  deriving (Show)

parseAndValidateExternalConfigs ::
  Path' Abs (Dir WaspProjectDir) ->
  TsConfigPaths ->
  IO (Either [CompileError] ExternalConfigs)
parseAndValidateExternalConfigs waspDir TsConfigPaths {srcTsConfig, waspTsConfig, rootTsConfig} = do
  -- NOTE: We use Validation instead of Either because we don't want to fail
  -- early. We want to collect all validation errors.
  userPackageJsonOrErrors <- parseUserPackageJson waspDir
  packageManagerOrError <- detectProjectPackageManager waspDir
  let packageManagerOrErrors = eitherToValidation $ left (pure . getUnsupportedPackageManagerErrorMessage) packageManagerOrError
  waspPackageJsonOrErrors <- readWaspPackageJson (fromRight defaultPackageManager packageManagerOrError) waspDir
  srcTsConfigOrErrors <- parseAndValidateSrcTsConfig waspDir srcTsConfig
  maybeWaspTsConfigOrErrors <- traverse (parseAndValidateWaspTsConfig waspDir) waspTsConfig
  maybeRootTsConfigOrErrors <- traverse (parseAndValidateRootTsConfig waspDir) rootTsConfig
  unitOrViteConfigErrors <- validateViteConfig waspDir

  return
    $ validationToEither
    $ ExternalConfigs
      <$> userPackageJsonOrErrors
      <*> waspPackageJsonOrErrors
      <*> packageManagerOrErrors
      <* srcTsConfigOrErrors
      <* sequenceA maybeWaspTsConfigOrErrors
      <* sequenceA maybeRootTsConfigOrErrors
      <* unitOrViteConfigErrors

readWaspPackageJson :: PackageManager -> Path' Abs (Dir WaspProjectDir) -> IO (Validation [CompileError] PackageJson)
readWaspPackageJson packageManager waspDir =
  eitherToValidation . first ((: []) . showError) <$> readInstalledWaspNpmPackageJson waspDir
  where
    showError installError =
      let (problem, advice) = describeInstalledWaspNpmPackageError packageManager installError
       in problem ++ ". " ++ advice
