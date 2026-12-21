module Wasp.Cli.Command.Build
  ( build,
  )
where

import Control.Lens (at, (%~), (&), (.~))
import Control.Monad (forM_, unless, when)
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value)
import Data.Aeson.Key qualified as Key
import Data.Aeson.Lens (key, _Object)
import Data.List (isSuffixOf)
import StrongPath (Abs, Dir, File, Path', Rel, castRel, fromRelDir, fromRelFile, (</>))
import System.FilePath (takeBaseName, takeExtension)
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Compile (compileIOWithOptions, reportErrorsThenWarnings)
import Wasp.Cli.Command.Message (runTaskC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.ProjectLock qualified as ProjectLock
import Wasp.CompileOptions (CompileOptions (..))
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.Setup (allSetupGoals)
import Wasp.NodePackageFFI (InstallablePackage (WaspSpecPackage), getInstallablePackageName)
import Wasp.Project (compileResultWarningsAndErrors)
import Wasp.Project.BuildType qualified as BuildType
import Wasp.Project.Common
  ( CompileError,
    CompileWarning,
    WaspProjectDir,
    generatedAppDirInWaspProjectDir,
    packageLockJsonInWaspProjectDir,
    publicDirInWaspProjectDir,
    srcDirInWaspProjectDir,
    srcTsConfig,
    tsConfigPaths,
    userPackageJsonInWaspProjectDir,
  )
import Wasp.Util.IO (copyDirectory, copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectory)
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

      liftIO (prepareFilesNecessaryForDockerBuild waspProjectDir buildDir) >>= \case
        Left err -> throwError $ CommandError "Failed to prepare files necessary for docker build" err
        Right () -> return ()
  where
    prepareFilesNecessaryForDockerBuild waspProjectDir buildDir = runExceptT $ do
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

      -- Docker can't copy a directory that doesn't exist, so we always create it.
      let publicDirInBuildDir = buildDir </> castRel publicDirInWaspProjectDir
      liftIO $ createDirectoryIfMissing publicDirInBuildDir
      doesPublicDirExist <- liftIO $ doesDirectoryExist (waspProjectDir </> publicDirInWaspProjectDir)
      when doesPublicDirExist $
        liftIO $
          copyDirectory (waspProjectDir </> publicDirInWaspProjectDir) publicDirInBuildDir

      -- The build runs Vite, which needs its config, and the configs of the
      -- tools it runs (e.g. PostCSS). We don't copy other files because they
      -- could have secrets.
      configFiles <- liftIO $ filter isJsConfigFile . fst <$> listDirectory waspProjectDir
      forM_ configFiles $ \configFile ->
        liftIO $ copyFile (waspProjectDir </> configFile) (buildDir </> castRel configFile)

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

    -- E.g. `vite.config.ts` and `postcss.config.mjs`.
    isJsConfigFile :: Path' (Rel WaspProjectDir) (File a) -> Bool
    isJsConfigFile file =
      ".config" `isSuffixOf` takeBaseName (fromRelFile file)
        && takeExtension (fromRelFile file) `elem` [".js", ".cjs", ".mjs", ".ts", ".cts", ".mts", ".json"]

    removeWaspSpecFromDevDependencies :: Value -> Value
    removeWaspSpecFromDevDependencies original =
      original & key "devDependencies" . _Object . at (Key.fromString waspSpecPackageName) .~ Nothing

    waspSpecPackageName :: String
    waspSpecPackageName = getInstallablePackageName WaspSpecPackage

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
