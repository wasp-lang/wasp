module Wasp.Cli.DevWaspNpmPackages
  ( devWaspNpmPackagesDirEnvVarName,
    isDevWaspCli,
    checkDirectlyRunWaspCanCreateProjects,
    pointProjectAtDevWaspNpmPackages,
    syncDevWaspNpmPackagesIntoProject,
    prepareDevWaspNpmPackagesForDockerBuild,
  )
where

import Control.Lens ((%~), (&))
import Control.Monad (filterM, forM_, unless, when, (>=>))
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (String), (.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Lens (key, _Object)
import Data.ByteString qualified as BS
import Data.Map qualified as M
import Data.Maybe (isJust)
import Data.Text qualified as T
import StrongPath (Abs, Dir, File, File', Path', Rel, fromAbsFile, parseAbsDir, parseRelFile, relfile, (</>))
import StrongPath qualified as SP
import System.Directory qualified as SD
import System.Environment (lookupEnv)
import Wasp.ExternalConfig.Npm.PackageJson qualified as PJ
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import Wasp.Project.WaspNpmPackage (dependsOnDevWaspNpmPackages)
import Wasp.Util.IO qualified as IOUtil
import Wasp.Util.InstallMethod (getGlobalInstallationCommand)
import Wasp.Util.Json (updateJsonFile)
import Wasp.Version (isRunByWaspCliNpmPackage)

{-
TODO(#2262): Once Wasp works with pnpm, the repo's Wasp apps join the pnpm
workspace and depend on \@wasp/wasp through `workspace:*`. Then this module is
only needed for projects outside the workspace, which `wasp new` creates with
the dev CLI, and for their Docker builds.

Lets the Wasp apps in this repo run against the Wasp in this repo, before its
npm packages are published. Only the dev Wasp CLI (@waspc/tools/wasp-cli-dev@
and the dev \@wasp/cli) sets 'devWaspNpmPackagesDirEnvVarName', and only
projects that develop Wasp itself depend on the tarballs, so this does nothing
for Wasp users.

Such a project depends on a tarball in its own dir:

> "dependencies": {
>   "@wasp/wasp": "file:./.wasp-dev-wasp.tgz"
> }

`mise run build:dev-packages` packs the packages into `waspc/.dev-packages/`
(see @mise-tasks/build/dev-packages.ts@), and the dev CLI copies the tarballs
from there into the project's dir ('syncDevWaspNpmPackagesIntoProject'). The
tarballs name each other by relative paths, so the project only names the
ones it lists itself, and nothing names a path of this machine.

A Docker build can only read its build context, so `wasp build` copies the
tarballs into it, and the Dockerfile copies them next to the package.json.
-}

devWaspNpmPackagesDirEnvVarName :: String
devWaspNpmPackagesDirEnvVarName = "WASP_DEV_PACKAGES_DIR"

-- | Whether this is a dev Wasp CLI, which runs against the Wasp npm packages
-- built in this repo. Only those set 'devWaspNpmPackagesDirEnvVarName'.
isDevWaspCli :: IO Bool
isDevWaspCli = isJust <$> getDevWaspNpmPackagesDir

-- | A Wasp binary that \@wasp/cli doesn't run is a development build, whose
-- version isn't on npm. The projects it creates can only depend on the dev Wasp
-- npm packages, so `wasp new` needs 'devWaspNpmPackagesDirEnvVarName'.
checkDirectlyRunWaspCanCreateProjects :: IO (Either String ())
checkDirectlyRunWaspCanCreateProjects = do
  isRunByNpmPackage <- isRunByWaspCliNpmPackage
  isDev <- isDevWaspCli
  return $
    if isRunByNpmPackage || isDev
      then Right ()
      else
        Left $
          unlines
            [ "Install Wasp with `" ++ getGlobalInstallationCommand Nothing ++ "`.",
              "If you're developing Wasp, run `mise run wasp-cli new` instead."
            ]

-- | Only for a dev Wasp CLI ('isDevWaspCli'). Points the Wasp packages that
-- the new project lists, e.g. \@wasp/wasp, at their dev tarballs, and puts
-- the tarballs into the project.
pointProjectAtDevWaspNpmPackages :: Path' Abs (Dir WaspProjectDir) -> IO ()
pointProjectAtDevWaspNpmPackages projectDir = do
  devPackages <- findDevWaspNpmPackages
  findUserPackageJsonFile projectDir
    >>= mapM_ (pointPackageJsonAtDevTarballs devPackages >=> either (ioError . userError) return)
  _ <- copyDevTarballsInto devPackages projectDir
  return ()

-- | Only for a dev Wasp CLI ('isDevWaspCli'). Puts the current dev tarballs
-- into a project that depends on them, e.g. after
-- `mise run build:dev-packages` packed new ones. Returns whether it changed
-- any, which means the project has to install them again.
syncDevWaspNpmPackagesIntoProject :: Path' Abs (Dir WaspProjectDir) -> IO Bool
syncDevWaspNpmPackagesIntoProject projectDir =
  readProjectPackageJson projectDir >>= \case
    Right packageJson | dependsOnDevWaspNpmPackages packageJson -> do
      devPackages <- findDevWaspNpmPackages
      copyDevTarballsInto devPackages projectDir
    _doesNotDependOnDevTarballs -> return False

-- | Docker's build context is `.wasp/out/`, so we copy the tarballs into it,
-- for the Dockerfile to copy them next to the package.json.
--
-- Only for a dev Wasp CLI ('isDevWaspCli'). Does nothing for a project that
-- doesn't depend on the dev packages (see 'dependsOnDevWaspNpmPackages').
prepareDevWaspNpmPackagesForDockerBuild ::
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir GeneratedAppDir) ->
  IO (Either String ())
prepareDevWaspNpmPackagesForDockerBuild waspProjectDir buildDir = runExceptT $ do
  packageJson <- either throwError return =<< liftIO (readProjectPackageJson waspProjectDir)
  when (dependsOnDevWaspNpmPackages packageJson) $ liftIO $ do
    devPackages <- findDevWaspNpmPackages
    _ <- copyDevTarballsInto devPackages buildDir
    return ()

readProjectPackageJson :: Path' Abs (Dir WaspProjectDir) -> IO (Either String PJ.PackageJson)
readProjectPackageJson projectDir =
  findUserPackageJsonFile projectDir
    >>= maybe (return $ Left "Couldn't find the project's package.json.") PJ.parsePackageJsonFile

data DevWaspNpmPackagesDir

data DevWaspNpmPackages = DevWaspNpmPackages
  { dir :: Path' Abs (Dir DevWaspNpmPackagesDir),
    -- | By package name.
    tarballFileNames :: M.Map PJ.PackageName (Path' (Rel DevWaspNpmPackagesDir) File')
  }

-- | The only place that reads 'devWaspNpmPackagesDirEnvVarName'.
getDevWaspNpmPackagesDir :: IO (Maybe (Path' Abs (Dir DevWaspNpmPackagesDir)))
getDevWaspNpmPackagesDir = lookupEnv devWaspNpmPackagesDirEnvVarName >>= traverse parseAbsDir

-- | Only for a dev Wasp CLI ('isDevWaspCli'). Fails when the dir has no valid
-- 'devWaspNpmPackagesManifestFile'.
findDevWaspNpmPackages :: IO DevWaspNpmPackages
findDevWaspNpmPackages =
  getDevWaspNpmPackagesDir
    >>= maybe (ioError $ userError $ devWaspNpmPackagesDirEnvVarName ++ " is not set.") readDevWaspNpmPackages
  where
    readDevWaspNpmPackages devPackagesDir = do
      let manifestFile = devPackagesDir </> devWaspNpmPackagesManifestFile
          failWith :: String -> IO a
          failWith reason = ioError $ userError $ fromAbsFile manifestFile ++ " " ++ reason ++ " Run `mise run build:dev-packages`."
      doesManifestExist <- IOUtil.doesFileExist manifestFile
      unless doesManifestExist $ failWith "does not exist."
      manifest :: DevWaspNpmPackagesManifest <- IOUtil.readFileBytes manifestFile >>= either (failWith . ("is not valid: " ++)) return . Aeson.eitherDecode
      either (failWith . ("lists an invalid tarball: " ++) . show) (return . DevWaspNpmPackages devPackagesDir) $
        traverse parseRelFile manifest.tarballs

-- | Written by `mise run build:dev-packages` into the dev packages dir. Names
-- the tarball of each dev Wasp npm package.
devWaspNpmPackagesManifestFile :: Path' (Rel d) File'
devWaspNpmPackagesManifestFile = [relfile|dev-packages.json|]

-- | The 'devWaspNpmPackagesManifestFile' as `mise run build:dev-packages`
-- writes it.
newtype DevWaspNpmPackagesManifest = DevWaspNpmPackagesManifest
  { -- | The tarball's file name of each package, by the package's name.
    tarballs :: M.Map PJ.PackageName FilePath
  }

instance Aeson.FromJSON DevWaspNpmPackagesManifest where
  parseJSON = Aeson.withObject "dev-packages.json" $ \v ->
    DevWaspNpmPackagesManifest <$> v .: "tarballs"

-- | Returns whether any tarball in the destination dir was missing or different.
copyDevTarballsInto :: DevWaspNpmPackages -> Path' Abs (Dir destinationDir) -> IO Bool
copyDevTarballsInto devPackages destinationDir = do
  changedTarballs <- filterM isMissingOrDifferentInDestination $ M.elems devPackages.tarballFileNames
  forM_ changedTarballs $ \tarball ->
    SD.copyFile (fromAbsFile $ devPackages.dir </> tarball) (fromAbsFile $ destinationDir </> SP.castRel tarball)
  return $ not $ null changedTarballs
  where
    isMissingOrDifferentInDestination tarball = do
      let tarballInDestination = destinationDir </> SP.castRel tarball
      doesTarballExist <- IOUtil.doesFileExist tarballInDestination
      if doesTarballExist
        then (/=) <$> BS.readFile (fromAbsFile tarballInDestination) <*> BS.readFile (fromAbsFile $ devPackages.dir </> tarball)
        else return True

pointPackageJsonAtDevTarballs :: DevWaspNpmPackages -> Path' Abs (File packageJson) -> IO (Either String ())
pointPackageJsonAtDevTarballs devPackages = updateJsonFile $ \packageJson ->
  packageJson
    & key "dependencies" . _Object %~ KM.mapWithKey pointAtDevTarball
    & key "devDependencies" . _Object %~ KM.mapWithKey pointAtDevTarball
  where
    pointAtDevTarball :: Key.Key -> Value -> Value
    pointAtDevTarball packageName specifier =
      maybe specifier (String . T.pack . ("file:./" ++) . SP.fromRelFile) $
        M.lookup (Key.toString packageName) devPackages.tarballFileNames
