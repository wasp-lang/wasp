{-# LANGUAGE NamedFieldPuns #-}

module Wasp.Cli.Command.Build
  ( build,
  )
where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import StrongPath (Abs, Dir, Path', castRel, fromRelDir, (</>))
import qualified StrongPath as SP
import qualified System.Directory as SD
import qualified System.FilePath as FP
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Compile (compileIOWithOptions, reportCompilationResult)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspNpmPackageAvailable (WaspNpmPackageAvailable (WaspNpmPackageAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Cli.DevWaspNpmPackages (isDevWaspCli, prepareDevWaspNpmPackagesForDockerBuild)
import Wasp.Cli.PnpmWorkspaceFile (pnpmWorkspaceFileName)
import qualified Wasp.Cli.PnpmWorkspaceFile as PnpmWorkspaceFile
import qualified Wasp.Cli.ProjectLock as ProjectLock
import Wasp.CompileOptions (CompileOptions (..))
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.Setup (allSetupGoals)
import qualified Wasp.Message as Msg
import Wasp.Node.PackageManager (PackageManager (..), detectProjectPackageManagerOrDefault, pnpmPackageManager)
import Wasp.Project (compileResultWarningsAndErrors)
import qualified Wasp.Project.BuildType as BuildType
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
  ValidNodeAndProjectPackageManager <- require

  let buildDir = waspProjectDir </> generatedAppDirInWaspProjectDir

  doesBuildDirExist <- liftIO $ doesDirectoryExist buildDir
  when doesBuildDirExist $ do
    cliSendMessageC
      $ Msg.Start
      $ "Clearing the content of the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory..."
    liftIO $ removeDirectory buildDir
    cliSendMessageC
      $ Msg.Success
      $ "Successfully cleared the contents of the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory."

  cliSendMessageC $ Msg.Start "Building wasp project..."

  console <- getConsole
  (warnings, errors) <- liftIO $ buildIO console waspProjectDir buildDir
  liftIO $ reportCompilationResult console.reporter (warnings, errors)
  unless (null errors)
    $ throwError
    $ CommandError "Building of wasp project failed"
    $ show (length errors) ++ " errors found."

  packageManager <- liftIO $ detectProjectPackageManagerOrDefault waspProjectDir
  liftIO (prepareFilesNecessaryForDockerBuild packageManager waspProjectDir buildDir) >>= \case
    Left err -> throwError $ CommandError "Failed to prepare files necessary for docker build" err
    Right () -> return ()

  cliSendMessageC
    $ Msg.Success
    $ "Your wasp project has been successfully built! Check it out in the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory."
  where
    prepareFilesNecessaryForDockerBuild packageManager waspProjectDir buildDir = runExceptT $ do
      let srcTsConfigPath = srcTsConfig tsConfigPaths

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

      liftIO $ mapM_ (copyLockfileIfExists waspProjectDir buildDir) packageManager.lockfiles
      when (packageManager == pnpmPackageManager) $ liftIO $ writePnpmWorkspaceFile waspProjectDir buildDir

      -- We need the main tsconfig.json file since the built server's TS config
      -- extends from it.
      liftIO $
        copyFile
          (waspProjectDir </> srcTsConfigPath)
          tsconfigJsonInBuildDir

      isDev <- liftIO isDevWaspCli
      when isDev
        $ ExceptT
        $ prepareDevWaspNpmPackagesForDockerBuild packageManager waspProjectDir buildDir packageJsonInBuildDir

    -- A project in a workspace has no lockfile of its own, its workspace root
    -- does. The Dockerfile then installs without one.
    copyLockfileIfExists waspProjectDir buildDir lockfile = do
      let lockfileInProjectDir = waspProjectDir </> castRel lockfile
      doesLockfileExist <- doesFileExist lockfileInProjectDir
      when doesLockfileExist $ copyFile lockfileInProjectDir (buildDir </> castRel lockfile)

    -- pnpm's settings, like the overrides and which packages may run install
    -- scripts. A project in a workspace takes them from its workspace root,
    -- without the root's list of workspace packages.
    writePnpmWorkspaceFile waspProjectDir buildDir =
      findInDirOrItsAncestors pnpmWorkspaceFileName (SP.fromAbsDir waspProjectDir) >>= \case
        Nothing -> return ()
        Just pnpmWorkspaceFile -> do
          settings <- PnpmWorkspaceFile.removeTopLevelKey "packages" . T.unpack <$> T.IO.readFile pnpmWorkspaceFile
          writeFile (SP.fromAbsDir buildDir FP.</> pnpmWorkspaceFileName) settings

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
          sendMessage = console.reporter.send,
          writeJobOutput = console.writeRawOutput,
          setupGoals = allSetupGoals
        }
