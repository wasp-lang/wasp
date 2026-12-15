module Wasp.Cli.Command.CreateNewProject.ArgumentsParser
  ( NewProjectArgs (..),
    newProjectArgsParser,
  )
where

import Data.List (intercalate)
import Options.Applicative qualified as Opt
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Node.PackageManager (PackageManager (..), supportedPackageManagers)

data NewProjectArgs = NewProjectArgs
  { projectName :: Maybe String,
    templateName :: Maybe String,
    shouldInstallDeps :: Bool,
    packageManagerName :: Maybe String
  }

newProjectArgsParser :: ArgsParser NewProjectArgs
newProjectArgsParser =
  ArgsParser "wasp new" $
    NewProjectArgs
      <$> Opt.optional projectNameParser
      <*> Opt.optional templateNameParser
      <*> shouldInstallDepsParser
      <*> Opt.optional packageManagerNameParser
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

    packageManagerNameParser :: Opt.Parser String
    packageManagerNameParser =
      Opt.strOption $
        Opt.long "package-manager"
          <> Opt.metavar "PACKAGE_MANAGER"
          <> Opt.help ("Package manager of the new project: " ++ intercalate ", " ((.executableName) <$> supportedPackageManagers) ++ ". Defaults to the one that ran Wasp")
