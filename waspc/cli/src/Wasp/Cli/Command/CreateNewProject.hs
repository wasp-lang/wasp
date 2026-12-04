module Wasp.Cli.Command.CreateNewProject
  ( createNewProject,
  )
where

import Control.Monad (unless, when)
import Control.Monad.Catch (bracket_)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Functor (($>))
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified StrongPath as SP
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory)
import System.Environment (lookupEnv)
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Call (Arguments)
import Wasp.Cli.Command.CreateNewProject.ArgumentsParser (NewProjectArgs (..), newProjectArgsParser)
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (availableStarterTemplates)
import Wasp.Cli.Command.CreateNewProject.InstallDependencies (installProjectDependencies)
import Wasp.Cli.Command.CreateNewProject.ProjectDescription
  ( NewProjectDescription (..),
    getAbsWaspProjectDir,
    obtainNewProjectDescription,
  )
import Wasp.Cli.Command.CreateNewProject.StarterTemplates
  ( StarterTemplate (..),
    TemplateMetadata (..),
    getTemplateStartingInstructions,
  )
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.Bundled (createProjectOnDiskFromBundledTemplate)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.GhReleaseArchive (createProjectOnDiskFromGhReleaseArchiveTemplate)
import Wasp.Cli.Command.Db.Migrate (migrateDev)
import Wasp.Cli.Command.Message (cliSendMessageC, cliWriteLineC)
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndInvokingPackageManager (ValidNodeAndInvokingPackageManager))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Prompter (Prompter (..))
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Cli.DevDb.ArgumentsParser (defaultDevDbOptions)
import Wasp.Cli.DevWaspNpmPackages (checkDirectlyRunWaspCanCreateProjects, isDevWaspCli, pointProjectAtDevWaspNpmPackages)
import Wasp.Cli.Util.Parser (withArguments)
import Wasp.Generator.DbGenerator.Common (MigrateArgs (..), defaultMigrateArgs)
import qualified Wasp.Message as Msg
import Wasp.Node.PackageManager (PackageManager (..), makeInstallCommand, makeRunScriptCommand, showPackageManagerCommand)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.Db (databaseUrlEnvVarName)
import Wasp.Util (indent)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)
import Wasp.Util.TextStyle (styleCode)
import qualified Wasp.Util.TextStyle as TextStyle

-- | It receives all of the arguments that were passed to the `wasp new` command.
createNewProject :: Arguments -> Command ()
createNewProject = withArguments newProjectArgsParser $ \args -> do
  ValidNodeAndInvokingPackageManager invokingPackageManager <- require
  liftIO checkDirectlyRunWaspCanCreateProjects
    >>= either (throwError . CommandError "Can't create a project with this Wasp binary") return
  newProjectDescription <- obtainNewProjectDescription args availableStarterTemplates invokingPackageManager
  let absWaspProjectDir = getAbsWaspProjectDir newProjectDescription
      needsMigration = newProjectDescription.template.metadata._migratesDbOnCreation
      packageManager = newProjectDescription.packageManager
  ensurePackageManagerIsInstalled packageManager

  createProjectOnDisk newProjectDescription
  isDev <- liftIO isDevWaspCli
  when isDev $ liftIO $ pointProjectAtDevWaspNpmPackages packageManager absWaspProjectDir
  console <- getConsole
  areDepsInstalled <- liftIO $ installDepsForNewProject console packageManager args._shouldInstallDeps absWaspProjectDir

  isDbMigrated <-
    if needsMigration && areDepsInstalled
      then migrateDbForNewProject absWaspProjectDir
      else return False

  liftIO $ printGettingStartedInstructionsForProject console newProjectDescription

  liftIO
    $ printExtraInstructionsForProject console.writeRawOutput
    $ showPackageManagerCommand
      <$> [makeInstallCommand packageManager | not areDepsInstalled]
        ++ [makeRunScriptCommand packageManager "wasp" ["db", "migrate-dev"] | needsMigration && not isDbMigrated]

-- | Every next step of a new project needs its package manager, so Wasp looks
-- for it before it creates anything.
ensurePackageManagerIsInstalled :: PackageManager -> Command ()
ensurePackageManagerIsInstalled packageManager = do
  isInstalled <- liftIO $ isJust <$> findExecutable packageManager.executableName
  unless isInstalled
    $ throwError
    $ CommandError "Package manager not found"
    $ "Couldn't find " ++ styleCode packageManager.executableName ++ ". Install it, or choose another package manager with " ++ styleCode "--package-manager" ++ "."

createProjectOnDisk :: NewProjectDescription -> Command ()
createProjectOnDisk
  newProjectDescription@(NewProjectDescription {template}) = do
    cliSendMessageC $ Msg.Start $ "Creating your project from the \"" ++ show template ++ "\" template..."
    case template of
      GhRepoReleaseArchiveTemplate {repo = ghRepoRef, archiveName = archiveName', archivePath = archivePath'} ->
        createProjectOnDiskFromGhReleaseArchiveTemplate newProjectDescription ghRepoRef archiveName' archivePath'
      BundledStarterTemplate {bundledPath = bundledPath'} ->
        liftIO $ createProjectOnDiskFromBundledTemplate newProjectDescription bundledPath'

-- | Installs the project's dependencies if the user wants it, and returns
-- whether they got installed. Asks the user if they didn't say so with an
-- argument. Without an interactive terminal there is nobody to ask, so it
-- goes with the question's default answer and installs them.
installDepsForNewProject :: Console -> PackageManager -> Maybe Bool -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO Bool
installDepsForNewProject console packageManager shouldInstallDepsArg absWaspProjectDir = do
  shouldInstallDeps <- maybe askIfInteractive return shouldInstallDepsArg
  if shouldInstallDeps then installDeps else return False
  where
    askIfInteractive = maybe (return True) askWhetherToInstallDeps console.prompter

    askWhetherToInstallDeps prompter =
      prompter.askForConfirmationDefaultingToYes $ "Install the dependencies with " ++ packageManager.name ++ "?"

    installDeps =
      installProjectDependencies console.writeRawOutput packageManager absWaspProjectDir >>= \case
        Right () -> return True
        Left _err -> do
          console.writeRawOutput Stdout . T.pack . (++ "\n") $
            TextStyle.applyStyles [TextStyle.Yellow] "Warning: The project was created, but dependency installation failed.\n"
          return False

-- | Creates and applies the project's initial migration, so users can run the
-- app right away. Returns whether the database got migrated.
--
-- The project was already created at this point, so a failure here only results
-- in a warning.
migrateDbForNewProject :: SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> Command Bool
migrateDbForNewProject absWaspProjectDir =
  (throwIfDbUrlInEnvironment >> inProjectDir (migrateDev (initialMigrateArgs, defaultDevDbOptions)) $> True)
    `catchError` warnAboutFailedMigration
  where
    initialMigrateArgs = defaultMigrateArgs {_migrationName = Just "initial-migration"}

    -- We leave the database alone if the user's environment points us to a specific
    -- one, since it might not be a throwaway dev database.
    throwIfDbUrlInEnvironment = do
      isDbUrlInEnvironment <- liftIO $ isJust <$> lookupEnv databaseUrlEnvVarName
      when isDbUrlInEnvironment
        $ throwError
        $ CommandError
          "Migration skipped"
          (databaseUrlEnvVarName ++ " is set in your environment, and that database might not be a throwaway dev database.")

    -- Commands find the project they work on through the current directory, and
    -- `wasp new` runs from outside of the project.
    inProjectDir action = do
      originalDir <- liftIO getCurrentDirectory
      bracket_
        (liftIO $ setCurrentDirectory $ SP.fromAbsDir absWaspProjectDir)
        (liftIO $ setCurrentDirectory originalDir)
        action

    warnAboutFailedMigration commandError = do
      cliWriteLineC
        $ TextStyle.applyStyles [TextStyle.Yellow]
        $ "Warning: The project was created, but its database wasn't migrated.\n"
          ++ _errorTitle commandError
          ++ ": "
          ++ _errorMsg commandError
          ++ "\n"
      return False

-- | This function assumes that the project dir was created inside the current working directory.
printGettingStartedInstructionsForProject :: Console -> NewProjectDescription -> IO ()
printGettingStartedInstructionsForProject console projectDescription = do
  let projectDirName = init . SP.toFilePath . SP.basename $ projectDescription.absTemplateOutputDir
  let instructions = getTemplateStartingInstructions projectDescription.packageManager projectDirName projectDescription.template
  console.reporter.send $ Msg.Success $ "Created a new Wasp app in `./" ++ projectDirName ++ "`."
  console.writeRawOutput Stdout . T.pack $ instructions ++ "\n"

printExtraInstructionsForProject :: WriteOutput -> [String] -> IO ()
printExtraInstructionsForProject _ [] = return ()
printExtraInstructionsForProject writeOutput steps =
  writeOutput Stdout
    . T.pack
    $ (++ "\n")
    $ TextStyle.applyStyles [TextStyle.Yellow]
    $ "Note: Before running your project, run the following setup steps:\n"
      ++ concatMap (\step -> indent 4 (styleCode step) ++ "\n") steps
