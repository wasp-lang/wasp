module Wasp.Node.PackageManager.Command
  ( DependencyType (..),
    makeInstallCommand,
    makeLockedInstallCommand,
    makeAddPackagesCommand,
    makeAddExactPackagesCommand,
    makeRunScriptCommand,
  )
where

import Wasp.Node.PackageManager.PackageManager (PackageManager (..), bunPackageManager, npmPackageManager)

-- | The command that installs the project's packages.
makeInstallCommand :: PackageManager -> String
makeInstallCommand packageManager = unwords [packageManager.name, "install"]

-- | The command that installs exactly what the lockfile says, and fails when
-- the lockfile doesn't match the package.json.
makeLockedInstallCommand :: PackageManager -> String
makeLockedInstallCommand packageManager
  | packageManager == npmPackageManager = unwords [packageManager.name, "ci"]
  | otherwise = unwords [makeInstallCommand packageManager, "--frozen-lockfile"]

data DependencyType = Runtime | Development
  deriving (Eq, Show)

-- | The command that adds the packages, given like @name\@version@, to the
-- project's package.json and installs them.
makeAddPackagesCommand :: PackageManager -> DependencyType -> [String] -> String
makeAddPackagesCommand packageManager dependencyType packageSpecifiers =
  unwords $ [packageManager.name, getAddSubcommand packageManager] ++ developmentFlag ++ packageSpecifiers
  where
    developmentFlag = case dependencyType of
      Runtime -> []
      Development
        | packageManager == bunPackageManager -> ["--dev"]
        | otherwise -> ["--save-dev"]

-- | Like 'makeAddPackagesCommand' for runtime dependencies, but the
-- package.json gets the exact versions instead of ranges.
makeAddExactPackagesCommand :: PackageManager -> [String] -> String
makeAddExactPackagesCommand packageManager packageSpecifiers =
  unwords $ [packageManager.name, getAddSubcommand packageManager, exactFlag] ++ packageSpecifiers
  where
    exactFlag
      | packageManager == bunPackageManager = "--exact"
      | otherwise = "--save-exact"

getAddSubcommand :: PackageManager -> String
getAddSubcommand packageManager
  | packageManager == npmPackageManager = "install"
  | otherwise = "add"

-- | The command that runs a script of the project's package.json with the
-- arguments.
makeRunScriptCommand :: PackageManager -> String -> [String] -> String
makeRunScriptCommand packageManager scriptName scriptArgs =
  unwords $ [packageManager.name, "run", scriptName] ++ argsSeparator ++ scriptArgs
  where
    -- npm keeps the flags that come before `--` for itself.
    argsSeparator = ["--" | packageManager == npmPackageManager && not (null scriptArgs)]
