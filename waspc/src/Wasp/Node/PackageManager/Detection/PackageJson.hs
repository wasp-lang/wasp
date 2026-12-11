module Wasp.Node.PackageManager.Detection.PackageJson
  ( readPackageJsonIfValid,
    packageManagerFromPackageManagerField,
    packageManagerFromDevEnginesField,
  )
where

import Control.Monad.Extra (ifM)
import Data.Either.Extra (eitherToMaybe)
import Data.Maybe (listToMaybe)
import StrongPath (Abs, File, Path')
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Node.PackageManager.PackageManager (PackageManager, parsePackageManagerExecutableName)
import Wasp.Util.IO (doesFileExist)

-- | If invalid, we look for other package manager detection sources.
readPackageJsonIfValid :: (P.PackageJsonFile f) => Path' Abs (File f) -> IO (Maybe P.PackageJson)
readPackageJsonIfValid packageJsonFile =
  ifM (doesFileExist packageJsonFile) (eitherToMaybe <$> P.parsePackageJsonFile packageJsonFile) (return Nothing)

-- | E.g.: @"packageManager": "pnpm\@9.12.1+sha512..."@.
packageManagerFromPackageManagerField :: P.PackageJson -> Maybe PackageManager
packageManagerFromPackageManagerField packageJson =
  packageJson.packageManager >>= parsePackageManagerExecutableName . takeWhile (/= '@')

-- | We take the first alternative as the project's preference and ignore the rest.
packageManagerFromDevEnginesField :: P.PackageJson -> Maybe PackageManager
packageManagerFromDevEnginesField packageJson =
  packageJson.devEngines >>= listToMaybe . (.packageManager) >>= parsePackageManagerExecutableName . (.name)
