module Wasp.Node.PackageManager.Command
  ( PackageManagerCommand (..),
    DependencyType (..),
    makeInstallCommand,
    makeLockedInstallCommand,
    makeAddPackagesCommand,
    makeAddExactPackagesCommand,
    makeRunScriptCommand,
    makeRunScriptCommandPrefix,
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

showPackageManagerCommand :: PackageManagerCommand -> String
showPackageManagerCommand command = unwords $ command.executable : command.arguments

-- | E.g.: @npm install@.
makeInstallCommand :: PackageManager -> PackageManagerCommand
makeInstallCommand packageManager = makeCommand packageManager ["install"]

-- | The command that installs exactly what the lockfile says or fails:
--
-- E.g.: @npm ci@, @pnpm install --frozen-lockfile@...
makeLockedInstallCommand :: PackageManager -> PackageManagerCommand
makeLockedInstallCommand packageManager
  | packageManager == npmPackageManager = makeCommand packageManager ["ci"]
  | packageManager == yarnBerryPackageManager = makeCommand packageManager ["install", "--immutable"]
  | otherwise = makeCommand packageManager ["install", "--frozen-lockfile"]

data DependencyType = RuntimeDependency | DevelopmentDependency
  deriving (Eq, Show)

-- | E.g.: @npm install --save-dev name\@version@, @bun add --dev name\@version@...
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

-- | The command that runs a @package.json@ script.
--
-- E.g.: @npm run <script> -- <args>@, @pnpm run <script> <args>@...
makeRunScriptCommand :: PackageManager -> String -> [String] -> PackageManagerCommand
makeRunScriptCommand packageManager scriptName = \case
  [] -> makeCommand packageManager ["run", scriptName]
  scriptArgs -> commandPrefix {arguments = commandPrefix.arguments ++ scriptArgs}
  where
    commandPrefix = makeRunScriptCommandPrefix packageManager scriptName

-- | The part of 'makeRunScriptCommand' that comes before the script's
-- arguments.
--
-- E.g.: @npm run <script> --@, @pnpm run <script>@...
makeRunScriptCommandPrefix :: PackageManager -> String -> PackageManagerCommand
makeRunScriptCommandPrefix packageManager scriptName =
  makeCommand packageManager $ ["run", scriptName] ++ argsSeparator
  where
    -- npm keeps the flags that come before `--` for itself.
    argsSeparator = ["--" | packageManager == npmPackageManager]

makeCommand :: PackageManager -> [String] -> PackageManagerCommand
makeCommand packageManager arguments =
  PackageManagerCommand {executable = packageManager.executableName, arguments}
