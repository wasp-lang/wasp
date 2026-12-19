module Wasp.Cli.Command.CreateNewProject
  ( createNewProject,
  )
where

import Control.Monad (when)
import Control.Monad.Catch (bracket_)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Functor (($>))
import Data.Maybe (isJust)
import Data.Text qualified as T
import StrongPath qualified as SP
import System.Directory (getCurrentDirectory, setCurrentDirectory)
import System.Environment (lookupEnv)
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Call (Arguments)
import Wasp.Cli.Command.Common (throwIfExeIsNotAvailable)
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
import Wasp.Cli.Command.Message (cliWriteLineC, runTaskC)
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndInvokingPackageManager (ValidNodeAndInvokingPackageManager), checkNodeAndPackageManagerVersions)
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevDb.ArgumentsParser (defaultDevDbOptions)
import Wasp.Cli.DevWaspNpmPackages (checkDirectlyRunWaspCanCreateProjects, isDevWaspCli, pointProjectAtDevWaspNpmPackages)
import Wasp.Cli.Util.Parser (withArguments)
import Wasp.Generator.DbGenerator.Common (MigrateArgs (..), defaultMigrateArgs)
import Wasp.Node.PackageManager (PackageManager (..), makeInstallCommand, makeRunScriptCommand, showPackageManagerCommand)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.Db (databaseUrlEnvVarName)
import Wasp.Util (indent)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)
import Wasp.Util.TextStyle (styleCode)
import Wasp.Util.TextStyle qualified as TextStyle

-- | It receives all of the arguments that were passed to the `wasp new` command.
createNewProject :: Arguments -> Command ()
createNewProject = withArguments newProjectArgsParser $ \args -> do
  packageManager <- maybe requireInvokingPackageManager requireChosenPackageManager args.packageManager
  liftIO checkDirectlyRunWaspCanCreateProjects
    >>= either (throwError . CommandError "Can't create a project with this Wasp binary") return
  newProjectDescription <- obtainNewProjectDescription args availableStarterTemplates packageManager
  let absWaspProjectDir = getAbsWaspProjectDir newProjectDescription
      needsMigration = newProjectDescription.template.metadata.migratesDbOnCreation

  runTaskC
    ("Creating your project from the \"" ++ show newProjectDescription.template ++ "\" template...")
    ("Created a new Wasp app in `./" ++ getProjectDirName newProjectDescription ++ "`.")
    $ createProjectOnDisk newProjectDescription
  isDev <- liftIO isDevWaspCli
  when isDev $ liftIO $ pointProjectAtDevWaspNpmPackages absWaspProjectDir
  console <- getConsole
  areDepsInstalled <-
    if args.shouldInstallDeps
      then liftIO $ installDepsForNewProject console packageManager absWaspProjectDir
      else return False

  isDbMigrated <-
    if needsMigration && areDepsInstalled
      then migrateDbForNewProject absWaspProjectDir
      else return False

  liftIO $ printGettingStartedInstructionsForProject console.writeRawOutput newProjectDescription

  liftIO
    $ printExtraInstructionsForProject console.writeRawOutput
    $ map showPackageManagerCommand
    $ [makeInstallCommand packageManager | not areDepsInstalled]
      ++ [makeRunScriptCommand packageManager "wasp" ["db", "migrate-dev"] | needsMigration && not isDbMigrated]
  where
    requireInvokingPackageManager = do
      ValidNodeAndInvokingPackageManager invokingPackageManager <- require
      return invokingPackageManager

    requireChosenPackageManager chosenPackageManager = do
      -- Every next step of a new project needs its package manager, so Wasp
      -- looks for it before it creates anything.
      throwIfExeIsNotAvailable chosenPackageManager.executableName $
        "Install it, or choose another package manager with " ++ styleCode "--package-manager" ++ "."
      checkNodeAndPackageManagerVersions chosenPackageManager
      return chosenPackageManager

createProjectOnDisk :: NewProjectDescription -> Command ()
createProjectOnDisk
  newProjectDescription@(NewProjectDescription {template}) =
    case template of
      GhRepoReleaseArchiveTemplate {repo = ghRepoRef, archiveName, archivePath} ->
        createProjectOnDiskFromGhReleaseArchiveTemplate newProjectDescription ghRepoRef archiveName archivePath
      BundledStarterTemplate {bundledPath} ->
        liftIO $ createProjectOnDiskFromBundledTemplate newProjectDescription bundledPath

-- | Returns whether the dependencies got installed.
installDepsForNewProject :: Console -> PackageManager -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO Bool
installDepsForNewProject console packageManager absWaspProjectDir =
  installProjectDependencies console.reporter console.writeRawOutput packageManager absWaspProjectDir >>= \case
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
    initialMigrateArgs = defaultMigrateArgs {migrationName = Just "initial-migration"}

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
          ++ commandError.errorTitle
          ++ ": "
          ++ commandError.errorMsg
          ++ "\n"
      return False

-- | This function assumes that the project dir was created inside the current working directory.
printGettingStartedInstructionsForProject :: WriteOutput -> NewProjectDescription -> IO ()
printGettingStartedInstructionsForProject writeRawOutput projectDescription = do
  let instructions = getTemplateStartingInstructions projectDescription.packageManager (getProjectDirName projectDescription) projectDescription.template
  writeRawOutput Stdout . T.pack $ instructions ++ "\n"

getProjectDirName :: NewProjectDescription -> String
getProjectDirName projectDescription = init . SP.toFilePath . SP.basename $ projectDescription.absTemplateOutputDir

printExtraInstructionsForProject :: WriteOutput -> [String] -> IO ()
printExtraInstructionsForProject _ [] = return ()
printExtraInstructionsForProject writeOutput steps =
  writeOutput Stdout
    . T.pack
    $ (++ "\n")
    $ TextStyle.applyStyles [TextStyle.Yellow]
    $ "Note: Before running your project, run the following setup steps:\n"
      ++ concatMap (\step -> indent 4 (styleCode step) ++ "\n") steps
