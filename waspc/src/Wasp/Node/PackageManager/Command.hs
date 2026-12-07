module Wasp.Node.PackageManager.Command
  ( PackageManagerCommand (..),
    DependencyType (..),
    makeInstallCommand,
    makeLockedInstallCommand,
    makeAddPackagesCommand,
    makeRunScriptCommand,
    showPackageManagerCommand,
  )
where

import Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    npmPackageManager,
    pnpmPackageManager,
    yarnBerryPackageManager,
  )

data PackageManagerCommand = PackageManagerCommand
  { executable :: String,
    arguments :: [String]
  }
  deriving (Eq, Show)

-- | The command as the user would type it, e.g. for a message.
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
  makeCommand packageManager $ [subcommand] ++ developmentFlag ++ packageSpecifiers
  where
    subcommand
      | packageManager == npmPackageManager = "install"
      | otherwise = "add"

    developmentFlag = case dependencyType of
      RuntimeDependency -> []
      DevelopmentDependency
        | packageManager `elem` [npmPackageManager, pnpmPackageManager] -> ["--save-dev"]
        | otherwise -> ["--dev"]

-- | The command that runs a @package.json@ script.
--
-- E.g.: @npm run <script> -- <args>@, @pnpm run <script> <args>@...
makeRunScriptCommand :: PackageManager -> String -> [String] -> PackageManagerCommand
makeRunScriptCommand packageManager scriptName scriptArgs =
  makeCommand packageManager $ ["run", scriptName] ++ argsSeparator ++ scriptArgs
  where
    -- npm keeps the flags that come before `--` for itself.
    argsSeparator = ["--" | packageManager == npmPackageManager && not (null scriptArgs)]

makeCommand :: PackageManager -> [String] -> PackageManagerCommand
makeCommand packageManager arguments =
  PackageManagerCommand {executable = packageManager.executableName, arguments}
