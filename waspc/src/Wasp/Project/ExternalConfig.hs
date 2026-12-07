module Wasp.Project.ExternalConfig
  ( parseAndValidateExternalConfigs,
    ExternalConfigs (..),
  )
where

import Data.Bifunctor (first)
import StrongPath (Abs, Dir, Path')
import Validation (Validation, eitherToValidation, validationToEither)
import Wasp.ExternalConfig.Npm.PackageJson (PackageJson)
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
    waspPackageJson :: PackageJson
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
  waspPackageJsonOrErrors <- readWaspPackageJson waspDir
  srcTsConfigOrErrors <- parseAndValidateSrcTsConfig waspDir srcTsConfig
  maybeWaspTsConfigOrErrors <- traverse (parseAndValidateWaspTsConfig waspDir) waspTsConfig
  maybeRootTsConfigOrErrors <- traverse (parseAndValidateRootTsConfig waspDir) rootTsConfig
  unitOrViteConfigErrors <- validateViteConfig waspDir

  return
    $ validationToEither
    $ ExternalConfigs
      <$> userPackageJsonOrErrors
      <*> waspPackageJsonOrErrors
      <* srcTsConfigOrErrors
      <* sequenceA maybeWaspTsConfigOrErrors
      <* sequenceA maybeRootTsConfigOrErrors
      <* unitOrViteConfigErrors

readWaspPackageJson :: Path' Abs (Dir WaspProjectDir) -> IO (Validation [CompileError] PackageJson)
readWaspPackageJson waspDir =
  eitherToValidation . first ((: []) . showError) <$> readInstalledWaspNpmPackageJson waspDir
  where
    showError installError = problem ++ ". " ++ advice
      where
        (problem, advice) = describeInstalledWaspNpmPackageError installError
