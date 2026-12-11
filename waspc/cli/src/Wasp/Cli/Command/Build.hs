{-# LANGUAGE NamedFieldPuns #-}

module Wasp.Cli.Command.Build
  ( build,
  )
where

import Control.Lens (at, (%~), (&), (.~))
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value)
import qualified Data.Aeson.Key as Key
import Data.Aeson.Lens (key, _Object)
import Data.Either (isRight)
import StrongPath (Abs, Dir, Path', castRel, fromRelDir, (</>))
import Wasp.Cli.Command (Command, getConsole, require, singleProblemError)
import Wasp.Cli.Command.Compile (compileIOWithOptions, describeCompileEnd, makeCompileError, reportWarningsIfAny)
import Wasp.Cli.Command.Message (runTaskC, runTaskWithResultC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Reporter (runTaskWithFixedTexts)
import qualified Wasp.Cli.ProjectLock as ProjectLock
import Wasp.CompileOptions (CompileOptions (..))
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.Setup (allSetupGoals)
import Wasp.NodePackageFFI (InstallablePackage (WaspSpecPackage), getInstallablePackageName)
import Wasp.Project (CompileResult (..), compileResultWarningsAndErrors)
import qualified Wasp.Project.BuildType as BuildType
import Wasp.Project.Common
  ( WaspProjectDir,
    generatedAppDirInWaspProjectDir,
    packageLockJsonInWaspProjectDir,
    srcDirInWaspProjectDir,
    srcTsConfig,
    tsConfigPaths,
    userPackageJsonInWaspProjectDir,
  )
import Wasp.TaskRunner (TaskRunner (..))
import Wasp.Util.IO (copyDirectory, copyFile, doesDirectoryExist, removeDirectory)
import Wasp.Util.Json (updateJsonFile)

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
  WaspSpecAvailable <- require
  ValidNodeAndProjectPackageManager <- require

  let buildDir = waspProjectDir </> generatedAppDirInWaspProjectDir

  doesBuildDirExist <- liftIO $ doesDirectoryExist buildDir
  when doesBuildDirExist
    $ runTaskC
      ("Clearing the content of the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory...")
      ("Successfully cleared the contents of the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory.")
      ("Failed to clear the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory")
    $ liftIO
    $ removeDirectory buildDir

  console <- getConsole
  compileResult <-
    runTaskWithResultC
      "Building wasp project..."
      (describeCompileEnd ("Your wasp project has been successfully built! Check it out in the " ++ fromRelDir generatedAppDirInWaspProjectDir ++ " directory.") buildFailedText)
      buildFailedText
      $ do
        compileResult <- liftIO $ buildIO console waspProjectDir buildDir
        when (isRight $ _compileOutcome compileResult) $
          liftIO (prepareFilesNecessaryForDockerBuild waspProjectDir buildDir) >>= \case
            Left err -> throwError $ singleProblemError "Failed to prepare files necessary for docker build" err
            Right () -> return ()
        return compileResult
  let (warnings, errors) = compileResultWarningsAndErrors compileResult
  unless (null errors) $ throwError $ makeCompileError errors warnings
  liftIO $ reportWarningsIfAny console.reporter warnings
  where
    buildFailedText = "Build failed"

    prepareFilesNecessaryForDockerBuild waspProjectDir buildDir = runExceptT $ do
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
      let packageLockJsonInBuildDir = buildDir </> castRel packageLockJsonInWaspProjectDir
      let tsconfigJsonInBuildDir = buildDir </> castRel srcTsConfigPath

      liftIO $
        copyFile
          (waspProjectDir </> userPackageJsonInWaspProjectDir)
          packageJsonInBuildDir

      liftIO $
        copyFile
          (waspProjectDir </> packageLockJsonInWaspProjectDir)
          packageLockJsonInBuildDir

      -- We need the main tsconfig.json file since the built server's TS config
      -- extends from it.
      liftIO $
        copyFile
          (waspProjectDir </> srcTsConfigPath)
          tsconfigJsonInBuildDir

      -- The user's `package.json` references `@wasp/spec` via `file:.wasp/spec`,
      -- but Docker's build context is `.wasp/out/` and doesn't include `.wasp/spec/`.
      -- We strip `@wasp/spec` from the build's `devDependencies` so that Docker's
      -- `npm ci` doesn't try to resolve the missing `file:` path.
      --
      -- The proper fix(es) are tracked in:
      --   - https://github.com/wasp-lang/wasp/issues/897
      --   - https://github.com/wasp-lang/wasp/issues/1769
      ExceptT $ updateJsonFile removeWaspSpecFromDevDependencies packageJsonInBuildDir
      -- Removing `@wasp/spec` from the package-lock.json file is not
      -- strictly necessary (`npm ci` installs fine without it). We still do
      -- it because:
      --   - Npm throws a warning if it detects a mismatch.
      --   - Npm has become more strict about this over time and will possibly
      --   upgrade the warning into an error in future versions.
      ExceptT $ updateJsonFile (key "packages" . key "" %~ removeWaspSpecFromDevDependencies) packageLockJsonInBuildDir

    removeWaspSpecFromDevDependencies :: Value -> Value
    removeWaspSpecFromDevDependencies original =
      original & key "devDependencies" . _Object . at (Key.fromString waspSpecPackageName) .~ Nothing

    waspSpecPackageName :: String
    waspSpecPackageName = getInstallablePackageName WaspSpecPackage

buildIO ::
  Console ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir GeneratedAppDir) ->
  IO CompileResult
buildIO console waspProjectDir buildDir = compileIOWithOptions options waspProjectDir buildDir
  where
    options =
      CompileOptions
        { waspProjectDir,
          buildType = BuildType.Production,
          taskRunner = TaskRunner (runTaskWithFixedTexts console.reporter),
          writeJobOutput = console.writeRawOutput,
          setupGoals = allSetupGoals
        }
