module Wasp.Cli.DevWaspNpmPackages
  ( devWaspNpmPackagesDirEnvVarName,
    devWaspNpmPackagesManifestFile,
    isDevWaspCli,
    checkDirectlyRunWaspCanCreateProjects,
    pointProjectAtDevWaspNpmPackages,
    prepareDevWaspNpmPackagesForDockerBuild,
  )
where

import Control.Lens ((%~), (&))
import Control.Monad (forM_, unless, when, (>=>))
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (String), parseJSON, (.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Lens (key, _Object)
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import Data.List (intercalate)
import qualified Data.Map as M
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T.Encoding
import StrongPath (Abs, Dir, File, File', Path', basename, fromAbsDir, fromAbsFile, fromRelDir, fromRelFile, parseAbsDir, parseRelFile, relfile, (</>))
import qualified StrongPath as SP
import qualified System.Directory as SD
import System.Environment (lookupEnv)
import qualified System.FilePath as FP
import qualified Wasp.ExternalConfig.Npm.PackageJson as PJ
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.DockerGenerator (devWaspNpmPackagesDirInGeneratedAppDir)
import Wasp.Node.PackageManager (PackageManager (..))
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import Wasp.Project.WaspNpmPackage (dependsOnDevWaspNpmPackages)
import qualified Wasp.Util.IO as IOUtil
import Wasp.Util.InstallMethod (getGlobalInstallationCommand)
import Wasp.Util.Json (readJsonFile, updateJsonFile)
import Wasp.Version (isRunByWaspCliNpmPackage)

{-
Lets Wasp projects run against the Wasp in this repo, before its npm packages
are published. Only the dev Wasp CLI (@waspc/tools/wasp-cli-dev@ and the dev
\@wasp/cli) sets 'devWaspNpmPackagesDirEnvVarName', and only projects that
develop Wasp depend on the unreleased packages, so this does nothing for Wasp
users.

The repo's own Wasp apps are part of its pnpm workspace and depend on
\@wasp/wasp through `workspace:*`. A project outside of the workspace, which
`wasp new` creates with the dev CLI, depends on a tarball instead:

> "dependencies": {
>   "@wasp/wasp": "file:/repo/waspc/.dev-packages/wasp-wasp-0.27.0.tgz"
> }

`mise run build:dev-packages` packs the packages into `waspc/.dev-packages/`
(see @mise-tasks/build/dev-packages.ts@) and lists the tarballs in
'devWaspNpmPackagesManifestFile' there. The tarballs name each other by their
absolute paths, so the project only names the ones it lists itself.

A Docker image can't reach the workspace or the tarballs, so `wasp build`
copies the tarballs into Docker's build context, and the Dockerfile puts them
at the same absolute paths in the image.
-}

devWaspNpmPackagesDirEnvVarName :: String
devWaspNpmPackagesDirEnvVarName = "WASP_DEV_PACKAGES_DIR"

-- | Written by `mise run build:dev-packages` into the dev packages dir. Names
-- the tarball of each dev Wasp npm package.
devWaspNpmPackagesManifestFile :: Path' (SP.Rel d) File'
devWaspNpmPackagesManifestFile = [relfile|dev-packages.json|]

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
-- the project lists, e.g. \@wasp/wasp, at their dev tarballs.
pointProjectAtDevWaspNpmPackages :: Path' Abs (Dir WaspProjectDir) -> IO ()
pointProjectAtDevWaspNpmPackages projectDir = do
  devPackages <- findDevWaspNpmPackages
  findUserPackageJsonFile projectDir
    >>= mapM_ (pointPackageJsonAtDevTarballs devPackages >=> either (ioError . userError) return)

-- | Docker's build context is `.wasp/out/`, so we copy the tarballs into it.
-- The Dockerfile puts them at the same absolute paths as here, where the
-- package.json and the tarballs themselves point. Lockfiles that name the
-- tarballs relative to the project get the absolute paths too, so the image
-- installs what the lockfile says.
--
-- Only for a dev Wasp CLI ('isDevWaspCli'). Does nothing for a project that
-- doesn't depend on the unreleased packages (see 'dependsOnDevWaspNpmPackages').
-- A project of the repo's pnpm workspace names the packages through
-- `workspace:`, so the build's package.json gets pointed at the tarballs.
prepareDevWaspNpmPackagesForDockerBuild ::
  PackageManager ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir GeneratedAppDir) ->
  Path' Abs (File packageJson) ->
  IO (Either String ())
prepareDevWaspNpmPackagesForDockerBuild packageManager waspProjectDir buildDir packageJsonInBuildDir = runExceptT $ do
  packageJson <- maybe (throwError "Couldn't read package.json in the build dir.") return =<< liftIO (readJsonFile packageJsonInBuildDir)
  parsedPackageJson <- either (throwError . ("Couldn't read package.json in the build dir: " ++)) return $ parseEither parseJSON (packageJson :: Value)
  when (dependsOnDevWaspNpmPackages parsedPackageJson) $ do
    devPackages <- liftIO findDevWaspNpmPackages
    liftIO $ copyTarballsIntoBuildDir devPackages
    ExceptT $ pointPackageJsonAtDevTarballs devPackages packageJsonInBuildDir
    liftIO $ forM_ packageManager.lockfiles $ pointLockfileAtAbsoluteTarballPaths devPackages . (buildDir </>) . SP.castRel
  where
    copyTarballsIntoBuildDir :: DevWaspNpmPackages -> IO ()
    copyTarballsIntoBuildDir devPackages = do
      let tarballsDirInBuildDir =
            fromAbsDir buildDir
              FP.</> fromRelDir devWaspNpmPackagesDirInGeneratedAppDir
              FP.</> FP.dropDrive (fromAbsDir devPackages.dir)
      SD.createDirectoryIfMissing True tarballsDirInBuildDir
      forM_ (M.elems devPackages.tarballs) $ \tarball ->
        SD.copyFile (fromAbsFile tarball) (tarballsDirInBuildDir FP.</> fromRelFile (basename tarball))

    -- npm and pnpm write a tarball's path relative to the project.
    pointLockfileAtAbsoluteTarballPaths :: DevWaspNpmPackages -> Path' Abs File' -> IO ()
    pointLockfileAtAbsoluteTarballPaths devPackages lockfile = do
      doesLockfileExist <- IOUtil.doesFileExist lockfile
      when doesLockfileExist $ do
        lockfileBytes <- BS.readFile $ fromAbsFile lockfile
        -- Bun's old lockfile is binary, and it names the tarballs by their absolute paths anyway.
        forM_ (T.Encoding.decodeUtf8' lockfileBytes) $
          IOUtil.writeFileFromText lockfile
            . T.replace (T.pack $ "file:" ++ devPackagesDirFromProjectDir ++ "/") (T.pack $ fileSpecifier $ fromAbsDir devPackages.dir)
      where
        devPackagesDirFromProjectDir = makeRelativePathWithParentDirs (fromAbsDir waspProjectDir) (fromAbsDir devPackages.dir)

    -- E.g. from `/a/b/c` to `/a/d` it is `../../d`.
    makeRelativePathWithParentDirs :: FilePath -> FilePath -> FilePath
    makeRelativePathWithParentDirs fromDir toDir =
      intercalate "/" $ map (const "..") (drop commonLength fromDirs) ++ drop commonLength toDirs
      where
        fromDirs = FP.splitDirectories $ FP.dropTrailingPathSeparator fromDir
        toDirs = FP.splitDirectories $ FP.dropTrailingPathSeparator toDir
        commonLength = length $ takeWhile id $ zipWith (==) fromDirs toDirs

data DevWaspNpmPackagesDir

data DevWaspNpmPackages = DevWaspNpmPackages
  { dir :: Path' Abs (Dir DevWaspNpmPackagesDir),
    -- | By package name.
    tarballs :: M.Map PJ.PackageName (Path' Abs File')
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
          failWith reason = ioError $ userError $ fromAbsFile manifestFile ++ " " ++ reason ++ " Run `mise run build:dev-packages`."
      doesManifestExist <- IOUtil.doesFileExist manifestFile
      unless doesManifestExist $ failWith "does not exist."
      manifest :: DevWaspNpmPackagesManifest <- IOUtil.readFileBytes manifestFile >>= either (failWith . ("is not valid: " ++)) return . Aeson.eitherDecode
      either (failWith . ("lists an invalid tarball: " ++) . show) (return . DevWaspNpmPackages devPackagesDir) $
        traverse (fmap (devPackagesDir </>) . parseRelFile) manifest.tarballFileNames

-- | The 'devWaspNpmPackagesManifestFile' as `mise run build:dev-packages`
-- writes it. Tarball file names are relative to the dev packages dir.
newtype DevWaspNpmPackagesManifest = DevWaspNpmPackagesManifest
  { tarballFileNames :: M.Map PJ.PackageName FilePath
  }

instance Aeson.FromJSON DevWaspNpmPackagesManifest where
  parseJSON = Aeson.withObject "dev-packages.json" $ \v ->
    DevWaspNpmPackagesManifest <$> v .: "tarballs"

pointPackageJsonAtDevTarballs :: DevWaspNpmPackages -> Path' Abs (File packageJson) -> IO (Either String ())
pointPackageJsonAtDevTarballs devPackages = updateJsonFile $ \packageJson ->
  packageJson
    & key "dependencies" . _Object %~ KM.mapWithKey pointAtDevTarball
    & key "devDependencies" . _Object %~ KM.mapWithKey pointAtDevTarball
  where
    pointAtDevTarball :: Key.Key -> Value -> Value
    pointAtDevTarball packageName specifier =
      maybe specifier (String . T.pack . fileSpecifier . fromAbsFile) $
        M.lookup (Key.toString packageName) devPackages.tarballs

-- | An npm `file:` specifier. npm wants forward slashes even on Windows, and a
-- backslash would also be an invalid escape once written into JSON.
fileSpecifier :: FilePath -> String
fileSpecifier filePath = "file:" ++ map toForwardSlash filePath
  where
    toForwardSlash '\\' = '/'
    toForwardSlash c = c
