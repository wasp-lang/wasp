module Wasp.Cli.Command.CreateNewProject.ProjectDescription
  ( obtainNewProjectDescription,
    NewProjectDescription (..),
    NewProjectName (..),
    NewProjectAppName (..),
    parseWaspProjectNameIntoAppName,
    obtainAvailableTemplateOutputDirPath,
    getAbsWaspProjectDir,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Char (isAlpha, isAlphaNum)
import Data.Either (fromRight)
import Data.List (find, intercalate)
import Data.List.NonEmpty (fromList)
import Path.IO (doesDirExist)
import StrongPath (Abs, Dir, Path', (</>))
import StrongPath.Path (toPathAbsDir)
import Wasp.AppSpec.Identifier (isValidWaspIdentifier)
import Wasp.Cli.Command (Command)
import Wasp.Cli.Command.CreateNewProject.ArgumentsParser
  ( NewProjectArgs (..),
    newProjectArgsParser,
  )
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (defaultStarterTemplate)
import Wasp.Cli.Command.CreateNewProject.Common (TemplateOutputDir, throwProjectCreationError)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates
  ( StarterTemplate,
    findTemplateByString,
    waspProjectDirFromTemplateOutputDir,
  )
import Wasp.Cli.Console.Prompter (Prompter)
import qualified Wasp.Cli.Console.Prompter as Prompter
import Wasp.Cli.FileSystem (getAbsPathToDirInCwd)
import Wasp.Cli.Util.Parser (requirePrompter)
import Wasp.Node.PackageManager
  ( PackageManager (..),
    defaultPackageManager,
    detectInvokingPackageManager,
    supportedPackageManagers,
  )
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Util (indent, kebabToCamelCase, whenM)

data NewProjectDescription = NewProjectDescription
  { _projectName :: NewProjectName,
    _appName :: NewProjectAppName,
    _template :: StarterTemplate,
    _packageManager :: PackageManager,
    _absTemplateOutputDir :: Path' Abs (Dir TemplateOutputDir)
  }

getAbsWaspProjectDir :: NewProjectDescription -> Path' Abs (Dir WaspProjectDir)
getAbsWaspProjectDir (NewProjectDescription {_absTemplateOutputDir = absTemplateOutputDir, _template = template}) =
  absTemplateOutputDir </> waspProjectDirFromTemplateOutputDir template

newtype NewProjectName = NewProjectName String

instance Show NewProjectName where
  show (NewProjectName name) = name

newtype NewProjectAppName = NewProjectAppName String

instance Show NewProjectAppName where
  show (NewProjectAppName name) = name

{-
  There are two ways of getting the project description:
  1. From CLI arguments

     wasp new <project-name> [-t <template-name>] [--package-manager <name>]

    - Project name is required.
    - Template name is optional, if not provided, we use the default template.
  2. Interactively

     wasp new

    - Project name is required.
    - Template name is required, we ask the user to choose from available templates.

  Either way, the package manager is the one from `--package-manager`. If not
  provided, we use the one that ran Wasp (e.g. pnpm for
  `pnpm dlx @wasp/cli new`), or the default one.
-}
obtainNewProjectDescription :: NewProjectArgs -> [StarterTemplate] -> Command NewProjectDescription
obtainNewProjectDescription NewProjectArgs {_projectName = projectNameArg, _templateName = templateNameArg, _packageManagerName = packageManagerNameArg} starterTemplates = do
  (projectName, appName, template) <- case projectNameArg of
    Just projectName -> obtainArgumentsFromCliCall projectName
    Nothing -> obtainArgumentsInteractively
  packageManager <- maybe (liftIO findInvokingPackageManagerOrDefault) findPackageManagerOrThrow packageManagerNameArg

  absTemplateOutputDir <- obtainAvailableTemplateOutputDirPath projectName
  return $ mkNewProjectDescription projectName appName absTemplateOutputDir template packageManager
  where
    obtainArgumentsFromCliCall projectName = do
      appName <- either throwProjectCreationError pure $ parseWaspProjectNameIntoAppName projectName
      template <- maybe (return defaultStarterTemplate) (findTemplateOrThrow starterTemplates) templateNameArg
      return (projectName, appName, template)

    obtainArgumentsInteractively = do
      prompter <- requirePrompter newProjectArgsParser
      projectName <- askForName prompter
      appName <- either throwProjectCreationError pure $ parseWaspProjectNameIntoAppName projectName
      template <- maybe (askForTemplate prompter starterTemplates) (findTemplateOrThrow starterTemplates) templateNameArg
      return (projectName, appName, template)

askForName :: Prompter -> Command String
askForName prompter =
  liftIO $ prompter.askForRequiredInput "Enter the project name (e.g. my-project)"

askForTemplate :: Prompter -> [StarterTemplate] -> Command StarterTemplate
askForTemplate prompter starterTemplates =
  liftIO $ Prompter.askToChoose prompter "Choose a starter template" $ fromList starterTemplates

parseWaspProjectNameIntoAppName :: String -> Either String NewProjectAppName
parseWaspProjectNameIntoAppName projectName
  | isValidProjectName projectName && isValidWaspIdentifier appName = Right $ NewProjectAppName appName
  | otherwise =
      Left . intercalate "\n" $
        [ "The project's name is not in a valid format! The project's name:",
          indent 2 "- must start with a letter or an underscore",
          indent 2 "- must contain only letters, numbers, dashes, or underscores",
          indent 2 "- must not be a Wasp keyword"
        ]
  where
    appName = kebabToCamelCase projectName

-- We validate the raw project name because it does not undergo the conversion
-- to app name, but the project directory is still created from it.
isValidProjectName :: String -> Bool
isValidProjectName [] = False
isValidProjectName (c : cs) = isStartChar c && all isNameChar cs
  where
    isStartChar ch = isAlpha ch || ch == '_'
    isNameChar ch = isAlphaNum ch || ch == '_' || ch == '-'

findTemplateOrThrow :: [StarterTemplate] -> String -> Command StarterTemplate
findTemplateOrThrow availableTemplates templateName = case findTemplateByString availableTemplates templateName of
  Just template -> return template
  Nothing -> throwProjectCreationError invalidTemplateNameError
  where
    invalidTemplateNameError =
      "The template '"
        <> templateName
        <> "' doesn't exist. Available starter templates are: "
        <> intercalate ", " (map show availableTemplates)
        <> "."

findPackageManagerOrThrow :: String -> Command PackageManager
findPackageManagerOrThrow packageManagerName =
  maybe (throwProjectCreationError invalidPackageManagerError) return $
    find ((== packageManagerName) . (.name)) supportedPackageManagers
  where
    invalidPackageManagerError =
      "Wasp doesn't work with the package manager '"
        <> packageManagerName
        <> "'. Choose one of: "
        <> intercalate ", " ((.name) <$> supportedPackageManagers)
        <> "."

-- | E.g. pnpm for `pnpm dlx @wasp/cli new`. The default one when the user ran
-- a globally installed Wasp, or when Wasp doesn't support the one that ran it.
findInvokingPackageManagerOrDefault :: IO PackageManager
findInvokingPackageManagerOrDefault = fromRight defaultPackageManager <$> detectInvokingPackageManager

obtainAvailableTemplateOutputDirPath :: String -> Command (Path' Abs (Dir TemplateOutputDir))
obtainAvailableTemplateOutputDirPath projectName = do
  absTemplateOutputDir <- getAbsPathToTemplateOutputDirInCwd projectName
  ensureTemplateOutputDirDoesNotExist projectName absTemplateOutputDir
  return absTemplateOutputDir
  where
    getAbsPathToTemplateOutputDirInCwd :: String -> Command (Path' Abs (Dir TemplateOutputDir))
    getAbsPathToTemplateOutputDirInCwd projectDirName = do
      liftIO (getAbsPathToDirInCwd projectDirName) >>= either throwError return
      where
        throwError err = throwProjectCreationError $ "Failed to get absolute path to template output dir: " ++ show err

    ensureTemplateOutputDirDoesNotExist :: String -> Path' Abs (Dir TemplateOutputDir) -> Command ()
    ensureTemplateOutputDirDoesNotExist projectDirName absTemplateOutputDir =
      do
        whenM (doesDirExist $ toPathAbsDir absTemplateOutputDir)
        $ throwProjectCreationError
        $ "Directory `"
          ++ projectDirName
          ++ "` already exists. Choose a different name or delete the directory first."

mkNewProjectDescription :: String -> NewProjectAppName -> Path' Abs (Dir TemplateOutputDir) -> StarterTemplate -> PackageManager -> NewProjectDescription
mkNewProjectDescription projectName appName absTemplateOutputDir template packageManager =
  NewProjectDescription
    { _projectName = NewProjectName projectName,
      _appName = appName,
      _template = template,
      _packageManager = packageManager,
      _absTemplateOutputDir = absTemplateOutputDir
    }
