module Wasp.Cli.Command.CreateNewProject.ArgumentsParser
  ( NewProjectArgs (..),
    newProjectArgsParser,
  )
where

import Control.Applicative ((<|>))
import Data.List (intercalate)
import qualified Options.Applicative as Opt
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Node.PackageManager (PackageManager (..), supportedPackageManagers)

data NewProjectArgs = NewProjectArgs
  { _projectName :: Maybe String,
    _templateName :: Maybe String,
    -- | Nothing when the user passed neither `--install` nor `--no-install`.
    _shouldInstallDeps :: Maybe Bool,
    _packageManagerName :: Maybe String
  }

newProjectArgsParser :: ArgsParser NewProjectArgs
newProjectArgsParser =
  ArgsParser "wasp new" $
    NewProjectArgs
      <$> Opt.optional projectNameParser
      <*> Opt.optional templateNameParser
      <*> Opt.optional shouldInstallDepsParser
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
      Opt.flag' True (Opt.long "install" <> Opt.help "Install the project's dependencies without asking")
        <|> Opt.flag' False (Opt.long "no-install" <> Opt.help "Don't install the project's dependencies")

    packageManagerNameParser :: Opt.Parser String
    packageManagerNameParser =
      Opt.strOption $
        Opt.long "package-manager"
          <> Opt.metavar "PACKAGE_MANAGER"
          <> Opt.help ("Package manager of the new project: " ++ intercalate ", " ((.executableName) <$> supportedPackageManagers) ++ ". Defaults to the one that ran Wasp")
