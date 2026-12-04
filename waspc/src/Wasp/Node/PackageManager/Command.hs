module Wasp.Node.PackageManager.Command
  ( PackageManagerCommand (..),
    DependencyType (..),
    makeInstallCommand,
    makeLockedInstallCommand,
    makeAddPackagesCommand,
    makeAddExactPackagesCommand,
    makeRunScriptCommand,
    showPackageManagerCommand,
  )
where

import Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    bunPackageManager,
    npmPackageManager,
    pnpmPackageManager,
    yarnBerryPackageManager,
  )

data PackageManagerCommand = PackageManagerCommand
  { executable :: String,
    arguments :: [String]
  }
  deriving (Eq, Show)

-- | The command as the user would type it in a shell.
showPackageManagerCommand :: PackageManagerCommand -> String
showPackageManagerCommand command = unwords $ command.executable : command.arguments

-- | The command that installs the project's packages.
makeInstallCommand :: PackageManager -> PackageManagerCommand
makeInstallCommand packageManager = makeCommand packageManager ["install"]

-- | The command that installs exactly what the lockfile says, and fails when
-- the lockfile doesn't match the package.json.
makeLockedInstallCommand :: PackageManager -> PackageManagerCommand
makeLockedInstallCommand packageManager
  | packageManager == npmPackageManager = makeCommand packageManager ["ci"]
  | packageManager == yarnBerryPackageManager = makeCommand packageManager ["install", "--immutable"]
  | otherwise = makeCommand packageManager ["install", "--frozen-lockfile"]

data DependencyType = RuntimeDependency | DevelopmentDependency
  deriving (Eq, Show)

-- | The command that adds the packages, given like @name\@version@, to the
-- project's package.json and installs them.
makeAddPackagesCommand :: PackageManager -> DependencyType -> [String] -> PackageManagerCommand
makeAddPackagesCommand packageManager dependencyType packageSpecifiers =
  makeCommand packageManager $ [getAddSubcommand packageManager] ++ developmentFlag ++ packageSpecifiers
  where
    developmentFlag = case dependencyType of
      RuntimeDependency -> []
      DevelopmentDependency
        | packageManager `elem` [npmPackageManager, pnpmPackageManager] -> ["--save-dev"]
        | otherwise -> ["--dev"]

-- | Like 'makeAddPackagesCommand' for runtime dependencies, but the
-- package.json gets the exact versions instead of ranges.
makeAddExactPackagesCommand :: PackageManager -> [String] -> PackageManagerCommand
makeAddExactPackagesCommand packageManager packageSpecifiers =
  makeCommand packageManager $ [getAddSubcommand packageManager, exactFlag] ++ packageSpecifiers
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
makeRunScriptCommand :: PackageManager -> String -> [String] -> PackageManagerCommand
makeRunScriptCommand packageManager scriptName scriptArgs =
  makeCommand packageManager $ ["run", scriptName] ++ argsSeparator ++ scriptArgs
  where
    -- npm keeps the flags that come before `--` for itself.
    argsSeparator = ["--" | packageManager == npmPackageManager && not (null scriptArgs)]

makeCommand :: PackageManager -> [String] -> PackageManagerCommand
makeCommand packageManager arguments =
  PackageManagerCommand {executable = packageManager.executableName, arguments}
