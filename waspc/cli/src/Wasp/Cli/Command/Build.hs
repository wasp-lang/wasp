module Wasp.Cli.Command.Build
  ( build,
  )
where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Text qualified as T
import Data.Text.IO qualified as T.IO
import StrongPath (Abs, Dir, Path', castRel, fromRelDir, reldir, (</>))
import StrongPath qualified as SP
import System.Directory qualified as SD
import System.FilePath qualified as FP
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Compile (compileIOWithOptions, reportErrorsThenWarnings)
import Wasp.Cli.Command.Message (runTaskC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspNpmPackageAvailable (WaspNpmPackageAvailable (WaspNpmPackageAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevWaspNpmPackages (isDevWaspCli, prepareDevWaspNpmPackagesForDockerBuild)
import Wasp.Cli.PnpmWorkspaceFile (pnpmWorkspaceFileName)
import Wasp.Cli.PnpmWorkspaceFile qualified as PnpmWorkspaceFile
import Wasp.Cli.ProjectLock qualified as ProjectLock
import Wasp.CompileOptions (CompileOptions (..))
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.Setup (allSetupGoals)
import Wasp.Node.PackageManager (PackageManager (..), pnpmPackageManager)
import Wasp.Project (compileResultWarningsAndErrors)
import Wasp.Project.BuildType qualified as BuildType
import Wasp.Project.Common
  ( CompileError,
    CompileWarning,
    WaspProjectDir,
    generatedAppDirInWaspProjectDir,
    srcDirInWaspProjectDir,
    srcTsConfig,
    tsConfigPaths,
    userPackageJsonInWaspProjectDir,
  )
import Wasp.Util.IO (copyDirectory, copyFile, doesDirectoryExist, doesFileExist, removeDirectory)

-- | Builds Wasp project that the current working directory is part of.
-- Does all the steps, from analysis to generation, and at the end writes generated code
-- to the disk, to the .wasp/out dir.
-- At the end, prints a report on how building went (by printing warnings, errors,
-- success/failure message, further steps, ...).
-- Finally, throws if there was a compile/build error.
-- Very similar to 'compile'.
build :: Command ()
build = ProjectLock.acquireExclusive $ do
  InWaspProject waspProjectDir <- require
  WaspNpmPackageAvailable <- require
  ValidNodeAndProjectPackageManager packageManager <- require

  let buildDir = waspProjectDir </> generatedAppDirInWaspProjectDir

  doesBuildDirExist <- liftIO $ doesDirectoryExist buildDir
  when doesBuildDirExist
    $ runTaskC
      ("Clearing the content of the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory...")
      ("Successfully cleared the contents of the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory.")
    $ liftIO
    $ removeDirectory buildDir

  runTaskC
    "Building wasp project..."
    ("Your wasp project has been successfully built! Check it out in the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory.")
    $ do
      console <- getConsole
      (warnings, errors) <- liftIO $ buildIO console waspProjectDir buildDir
      liftIO $ reportErrorsThenWarnings console.reporter (warnings, errors)
      unless (null errors)
        $ throwError
        $ CommandError "Building of wasp project failed"
        $ show (length errors) ++ " errors found."

      liftIO (prepareFilesNecessaryForDockerBuild packageManager waspProjectDir buildDir) >>= \case
        Left err -> throwError $ CommandError "Failed to prepare files necessary for docker build" err
        Right () -> return ()
  where
    prepareFilesNecessaryForDockerBuild packageManager waspProjectDir buildDir = runExceptT $ do
      let srcTsConfigPath = tsConfigPaths.srcTsConfig

      -- Until we implement the solution described in https://github.com/wasp-lang/wasp/issues/1769,
      -- we're copying all files and folders necessary for Docker build into the .wasp/out directory.
      -- We chose this approach for 0.12.0 (instead of building from the project root) because:
      --   - The Docker build context remains small (~1.5 MB vs ~900 MB).
      --   - We don't risk copying possible secrets from the project root into Docker's build context.
      --   - The commands for building the project stay the same as before
      --     0.12.0, which is good for both us (e.g., for fly deployment) and our
      --     users  (no changes in CI/CD scripts).
      -- For more details, read the issue linked above.
      liftIO $
        copyDirectory
          (waspProjectDir </> srcDirInWaspProjectDir)
          (buildDir </> castRel srcDirInWaspProjectDir)

      let packageJsonInBuildDir = buildDir </> castRel userPackageJsonInWaspProjectDir
      let tsconfigJsonInBuildDir = buildDir </> castRel srcTsConfigPath

      liftIO $
        copyFile
          (waspProjectDir </> userPackageJsonInWaspProjectDir)
          packageJsonInBuildDir

      liftIO $ mapM_ (copyFileFromProjectIfExists waspProjectDir buildDir) $ packageManager.lockfiles ++ packageManager.sharedConfigFiles
      liftIO $
        if packageManager == pnpmPackageManager
          then copyPnpmSettings waspProjectDir buildDir
          else copyPatches (SP.fromAbsDir waspProjectDir) buildDir

      -- We need the main tsconfig.json file since the built server's TS config
      -- extends from it.
      liftIO $
        copyFile
          (waspProjectDir </> srcTsConfigPath)
          tsconfigJsonInBuildDir

      isDev <- liftIO isDevWaspCli
      when isDev
        $ ExceptT
        $ prepareDevWaspNpmPackagesForDockerBuild waspProjectDir buildDir packageJsonInBuildDir packageManager

    -- A project in a workspace has no lockfile of its own, its workspace root
    -- does. The Dockerfile then installs without one.
    copyFileFromProjectIfExists waspProjectDir buildDir file = do
      let fileInProjectDir = waspProjectDir </> castRel file
      doesExist <- doesFileExist fileInProjectDir
      when doesExist $ copyFile fileInProjectDir (buildDir </> castRel file)

    -- The changes to installed packages that `pnpm patch`, `bun patch` and
    -- patch-package keep in `patches/` by default, next to the settings that
    -- name them.
    copyPatches dirWithSettings buildDir = do
      patchesDir <- SP.parseAbsDir $ dirWithSettings FP.</> "patches"
      doPatchesExist <- doesDirectoryExist patchesDir
      when doPatchesExist $ copyDirectory patchesDir (buildDir </> [reldir|patches|])

    -- pnpm's settings, like the overrides and which packages may run install
    -- scripts. A project in a workspace takes them from its workspace root,
    -- without the root's list of workspace packages.
    copyPnpmSettings waspProjectDir buildDir =
      findInDirOrItsAncestors pnpmWorkspaceFileName (SP.fromAbsDir waspProjectDir) >>= \case
        Nothing -> copyPatches (SP.fromAbsDir waspProjectDir) buildDir
        Just pnpmWorkspaceFile -> do
          settings <- PnpmWorkspaceFile.removeTopLevelKey "packages" . T.unpack <$> T.IO.readFile pnpmWorkspaceFile
          writeFile (SP.fromAbsDir buildDir FP.</> pnpmWorkspaceFileName) settings
          copyPatches (FP.takeDirectory pnpmWorkspaceFile) buildDir

    findInDirOrItsAncestors fileName dir = do
      let file = dir FP.</> fileName
      let parentDir = FP.takeDirectory dir
      doesFileExistInDir <- SD.doesFileExist file
      if doesFileExistInDir
        then return $ Just file
        else if parentDir == dir then return Nothing else findInDirOrItsAncestors fileName parentDir

buildIO ::
  Console ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir GeneratedAppDir) ->
  IO ([CompileWarning], [CompileError])
buildIO console waspProjectDir buildDir = compileResultWarningsAndErrors <$> compileIOWithOptions options waspProjectDir buildDir
  where
    options =
      CompileOptions
        { waspProjectDir,
          buildType = BuildType.Production,
          reporter = console.reporter,
          writeJobOutput = console.writeRawOutput,
          setupGoals = allSetupGoals
        }
