module TestPackageManagers
  ( getSelectedPackageManagers,
    selectedPackageManagersEnvVarName,
    defaultTestPackageManager,
  )
where

import Data.List (intercalate, nub)
import System.Environment (lookupEnv)
import Wasp.Node.PackageManager (PackageManager (..), pnpmPackageManager, supportedPackageManagers)

-- | The package managers the shell tests run with, once with each of them.
-- The snapshot tests don't depend on this selection.
getSelectedPackageManagers :: IO [PackageManager]
getSelectedPackageManagers =
  lookupEnv selectedPackageManagersEnvVarName
    >>= either fail return . parseSelectedPackageManagers . maybe [] splitOnCommas
  where
    splitOnCommas = words . map (\char -> if char == ',' then ' ' else char)

selectedPackageManagersEnvVarName :: String
selectedPackageManagersEnvVarName = "WASP_E2E_TEST_PACKAGE_MANAGERS"

-- | The golden snapshots hold what this package manager produces.
defaultTestPackageManager :: PackageManager
defaultTestPackageManager = pnpmPackageManager

parseSelectedPackageManagers :: [String] -> Either String [PackageManager]
parseSelectedPackageManagers [] = Right [defaultTestPackageManager]
parseSelectedPackageManagers names
  | names == [allPackageManagersName] = Right supportedPackageManagers
  | otherwise = nub <$> mapM parsePackageManager names
  where
    parsePackageManager name =
      maybe (Left $ makeUnknownPackageManagerMessage name) Right $
        lookup name [(packageManager.executableName, packageManager) | packageManager <- supportedPackageManagers]

    makeUnknownPackageManagerMessage name =
      selectedPackageManagersEnvVarName
        ++ " names the package manager '"
        ++ name
        ++ "', which the e2e tests can't run with. Use a comma-separated list of "
        ++ intercalate ", " (map (.executableName) supportedPackageManagers)
        ++ ", or '"
        ++ allPackageManagersName
        ++ "'."

    allPackageManagersName = "all"
