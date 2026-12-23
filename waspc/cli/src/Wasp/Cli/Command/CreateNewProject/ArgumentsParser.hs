module Wasp.Cli.Command.CreateNewProject.ArgumentsParser
  ( NewProjectArgs (..),
    newProjectArgsParser,
  )
where

import Data.List (find, intercalate)
import Options.Applicative qualified as Opt
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Node.PackageManager (PackageManager (..), supportedPackageManagers)

data NewProjectArgs = NewProjectArgs
  { projectName :: Maybe String,
    templateName :: Maybe String,
    shouldInstallDeps :: Bool,
    packageManager :: Maybe PackageManager
  }

newProjectArgsParser :: ArgsParser NewProjectArgs
newProjectArgsParser =
  ArgsParser "wasp new" $
    NewProjectArgs
      <$> Opt.optional projectNameParser
      <*> Opt.optional templateNameParser
      <*> shouldInstallDepsParser
      <*> Opt.optional packageManagerParser
  where
    projectNameParser :: Opt.Parser String
    projectNameParser =
      Opt.strArgument $
        Opt.metavar "PROJECT_NAME"
          <> Opt.help "Name of the new project. Required when running non-interactively"

    templateNameParser :: Opt.Parser String
    templateNameParser =
      Opt.strOption $
        Opt.long "template"
          <> Opt.short 't'
          <> Opt.metavar "TEMPLATE_NAME"
          <> Opt.help "Template to use for the new project"

    shouldInstallDepsParser :: Opt.Parser Bool
    shouldInstallDepsParser =
      fmap not . Opt.switch $
        Opt.long "no-install"
          <> Opt.help "Skip installing the project's dependencies"

    packageManagerParser :: Opt.Parser PackageManager
    packageManagerParser =
      Opt.option (Opt.eitherReader parseSupportedPackageManager) $
        Opt.long "package-manager"
          <> Opt.metavar "PACKAGE_MANAGER"
          <> Opt.help ("Package manager of the new project: " ++ supportedPackageManagerExecutableNames ++ ". Defaults to the one that ran Wasp")

    parseSupportedPackageManager :: String -> Either String PackageManager
    parseSupportedPackageManager executableName =
      maybe (Left unsupportedPackageManagerError) Right $
        find ((== executableName) . (.executableName)) supportedPackageManagers
      where
        unsupportedPackageManagerError =
          "Wasp doesn't work with the package manager '"
            ++ executableName
            ++ "'. Choose one of: "
            ++ supportedPackageManagerExecutableNames
            ++ "."

    supportedPackageManagerExecutableNames :: String
    supportedPackageManagerExecutableNames = intercalate ", " $ (.executableName) <$> supportedPackageManagers
