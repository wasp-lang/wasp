module Wasp.Node.PackageManager.Command
  ( DependencyType (..),
    makeInstallCommand,
    makeLockedInstallCommand,
    makeAddPackagesCommand,
    makeRunScriptCommand,
  )
where

import Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    npmPackageManager,
    pnpmPackageManager,
    yarnBerryPackageManager,
  )

makeInstallCommand :: PackageManager -> String
makeInstallCommand packageManager = unwords [packageManager.executableName, "install"]

makeLockedInstallCommand :: PackageManager -> String
makeLockedInstallCommand packageManager
  | packageManager == npmPackageManager = unwords [packageManager.executableName, "ci"]
  | packageManager == yarnBerryPackageManager = unwords [makeInstallCommand packageManager, "--immutable"]
  | otherwise = unwords [makeInstallCommand packageManager, "--frozen-lockfile"]

data DependencyType = RuntimeDependency | DevelopmentDependency
  deriving (Eq, Show)

makeAddPackagesCommand :: PackageManager -> DependencyType -> [String] -> String
makeAddPackagesCommand packageManager dependencyType packageSpecifiers =
  unwords $ [packageManager.executableName, subcommand] ++ developmentFlag ++ packageSpecifiers
  where
    subcommand
      | packageManager == npmPackageManager = "install"
      | otherwise = "add"

    developmentFlag = case dependencyType of
      RuntimeDependency -> []
      DevelopmentDependency
        | packageManager `elem` [npmPackageManager, pnpmPackageManager] -> ["--save-dev"]
        | otherwise -> ["--dev"]

makeRunScriptCommand :: PackageManager -> String -> [String] -> String
makeRunScriptCommand packageManager scriptName scriptArgs =
  unwords $ [packageManager.executableName, "run", scriptName] ++ argsSeparator ++ scriptArgs
  where
    -- npm keeps the flags that come before `--` for itself.
    argsSeparator = ["--" | packageManager == npmPackageManager && not (null scriptArgs)]
