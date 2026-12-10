module Wasp.Cli.DevWaspNpmPackages
  ( devWaspNpmPackagesDirEnvVarName,
    devWaspNpmPackagesManifestFile,
    isDevWaspCli,
    checkDirectlyRunWaspCanCreateProjects,
    pointProjectAtDevWaspNpmPackages,
    prepareDevWaspNpmPackagesForDockerBuild,
  )
where

import Control.Lens ((%~), (&), (^?))
import Control.Monad (forM_, unless, (>=>))
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (String), (.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Lens (key, _Object, _String)
import Data.List (isPrefixOf, isSuffixOf, nub, stripPrefix)
import qualified Data.Map as M
import Data.Maybe (isJust)
import qualified Data.Text as T
import StrongPath (Abs, Dir, File, File', Path', Rel, fromAbsFile, fromRelDir, parseAbsDir, parseRelFile, reldir, relfile, (</>))
import qualified StrongPath as SP
import qualified System.Directory as SD
import System.Environment (lookupEnv)
import qualified System.FilePath as FP
import qualified Wasp.ExternalConfig.Npm.PackageJson as PJ
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.WaspLibs.Common (LibsRootDir, libsRootDirInGeneratedAppDir)
import Wasp.NpmPackageNames (waspNpmScope)
import Wasp.Project.Common (WaspProjectDir, generatedAppDirInWaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import qualified Wasp.Util.IO as IOUtil
import Wasp.Util.InstallMethod (getGlobalInstallationCommand)
import Wasp.Util.Json (readJsonFile, updateJsonFile)
import Wasp.Version (isRunByWaspCliNpmPackage)

{-
TODO(#2262): Once Wasp works with pnpm, the repo's Wasp apps join the pnpm
workspace and depend on \@wasp/wasp through `workspace:*`. Then this module is
only needed for projects outside the workspace, which `wasp new` creates with
the dev CLI, and for their Docker builds.

Lets the Wasp apps in this repo run against the Wasp in this repo, before its
npm packages are published. Only the dev Wasp CLI (@waspc/tools/wasp-cli-dev@
and the dev \@wasp/cli, see @waspc/tools/devCliSubPackage.ts@) sets
'devWaspNpmPackagesDirEnvVarName', and only projects in this repo depend on
the tarballs, so this does nothing for Wasp users.

`mise run build:dev-packages` packs the packages into `waspc/.dev-packages/`
(see @mise-tasks/build/dev-packages.ts@) and lists the tarballs in
'devWaspNpmPackagesManifestFile' there. The tarballs depend on each other as
files in the same dir, so a project only depends on the \@wasp/wasp tarball:

> "dependencies": {
>   "@wasp/wasp": "file:../../waspc/.dev-packages/wasp-wasp-0.27.0.tgz"
> }

With the env var set, `wasp new` points the new project at the tarball, and
`wasp build` copies the tarballs into Docker's build context.
-}

devWaspNpmPackagesDirEnvVarName :: String
devWaspNpmPackagesDirEnvVarName = "WASP_DEV_PACKAGES_DIR"

-- | Whether this is a dev Wasp CLI, which runs against the Wasp npm packages
-- built in this repo. Only those set 'devWaspNpmPackagesDirEnvVarName'.
isDevWaspCli :: IO Bool
isDevWaspCli = isJust <$> getDevWaspNpmPackagesDir

data DevWaspNpmPackagesDir

-- | The only place that reads 'devWaspNpmPackagesDirEnvVarName'.
getDevWaspNpmPackagesDir :: IO (Maybe (Path' Abs (Dir DevWaspNpmPackagesDir)))
getDevWaspNpmPackagesDir = lookupEnv devWaspNpmPackagesDirEnvVarName >>= traverse parseAbsDir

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

-- | Written by `mise run build:dev-packages` into the dev packages dir. Names
-- the tarball of each dev package.
devWaspNpmPackagesManifestFile :: Path' (Rel d) File'
devWaspNpmPackagesManifestFile = [relfile|dev-packages.json|]

-- | Only for a dev Wasp CLI ('isDevWaspCli'). Points the dev packages that the
-- new project depends on at their tarballs. For a new project that is
-- \@wasp/wasp, whose tarball brings the rest.
pointProjectAtDevWaspNpmPackages :: Path' Abs (Dir WaspProjectDir) -> IO ()
pointProjectAtDevWaspNpmPackages projectDir = do
  tarballs <- findDevWaspNpmPackageTarballs
  findUserPackageJsonFile projectDir
    >>= mapM_ (updateJsonFile (pointAtTarballs tarballs) >=> either (ioError . userError) return)
  where
    pointAtTarballs :: M.Map PJ.PackageName (Path' Abs File') -> Value -> Value
    pointAtTarballs tarballs packageJson = foldr (\field -> key field . _Object %~ KM.mapWithKey pointAtTarball) packageJson dependencyFields
      where
        pointAtTarball packageName specifier =
          maybe specifier (String . T.pack . fileSpecifier . fromAbsFile) $
            M.lookup (Key.toString packageName) tarballs

-- | The tarball of each dev package, by the package's name. Only for a dev
-- Wasp CLI ('isDevWaspCli'). Fails when the dev packages dir has no valid
-- 'devWaspNpmPackagesManifestFile'.
findDevWaspNpmPackageTarballs :: IO (M.Map PJ.PackageName (Path' Abs File'))
findDevWaspNpmPackageTarballs =
  getDevWaspNpmPackagesDir
    >>= maybe (ioError $ userError $ devWaspNpmPackagesDirEnvVarName ++ " is not set.") readTarballs
  where
    readTarballs devPackagesDir = do
      let manifestFile = devPackagesDir </> devWaspNpmPackagesManifestFile
          failWith reason = ioError $ userError $ fromAbsFile manifestFile ++ " " ++ reason ++ " Run `mise run build:dev-packages`."
      doesManifestExist <- IOUtil.doesFileExist manifestFile
      unless doesManifestExist $ failWith "does not exist."
      manifest :: DevWaspNpmPackagesManifest <- IOUtil.readFileBytes manifestFile >>= either (failWith . ("is not valid: " ++)) return . Aeson.eitherDecode
      either (failWith . ("lists an invalid tarball: " ++) . show) return $
        traverse (fmap (devPackagesDir </>) . parseRelFile) manifest.tarballFileNames

-- | The 'devWaspNpmPackagesManifestFile' as `mise run build:dev-packages`
-- writes it. Tarball file names are relative to the dev packages dir.
newtype DevWaspNpmPackagesManifest = DevWaspNpmPackagesManifest
  { tarballFileNames :: M.Map PJ.PackageName FilePath
  }

instance Aeson.FromJSON DevWaspNpmPackagesManifest where
  parseJSON = Aeson.withObject "dev-packages.json" $ \v ->
    DevWaspNpmPackagesManifest <$> v .: "tarballs"

data DevTarballsDir

-- | Where `wasp build` copies the dev tarballs, next to the Wasp lib tarballs.
devTarballsDirInGeneratedAppDir :: Path' (Rel GeneratedAppDir) (Dir DevTarballsDir)
devTarballsDirInGeneratedAppDir = libsRootDirInGeneratedAppDir </> devTarballsDirInLibsRootDir
  where
    devTarballsDirInLibsRootDir :: Path' (Rel LibsRootDir) (Dir DevTarballsDir)
    devTarballsDirInLibsRootDir = [reldir|wasp|]

-- | TODO(#4824): The tarballs go next to the Wasp lib tarballs. Once the
-- generated code stops being npm workspaces, the libs dir goes away, so pick
-- another place in the build context.
--
-- Docker's build context is `.wasp/out/`, so we copy the tarballs into it and
-- point the build's package.json and lock at the copies. The copies have the
-- same bytes and name each other as files in the same dir, so `npm ci` still
-- finds the lock in sync and installs what it says.
--
-- Only for a dev Wasp CLI ('isDevWaspCli'). Does nothing for a project that
-- doesn't depend on the tarballs. Reads them from the project's package.json.
prepareDevWaspNpmPackagesForDockerBuild ::
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir GeneratedAppDir) ->
  Path' Abs (File packageJson) ->
  Path' Abs (File packageLockJson) ->
  IO (Either String ())
prepareDevWaspNpmPackagesForDockerBuild waspProjectDir buildDir packageJsonInBuildDir packageLockJsonInBuildDir = runExceptT $ do
  packageJson <- maybe (throwError "Couldn't read package.json in the build dir.") return =<< liftIO (readJsonFile packageJsonInBuildDir)
  let tarballDirs = nub $ map FP.takeDirectory $ getDevTarballPaths packageJson
  unless (null tarballDirs) $ do
    tarballFileNames <- liftIO $ concat <$> mapM copyTarballsIntoBuildDir tarballDirs
    ExceptT $ updateJsonFile (pointRootDependenciesAtCopiedTarballs tarballFileNames) packageJsonInBuildDir
    ExceptT $ updateJsonFile (pointLockAtCopiedTarballs tarballFileNames) packageLockJsonInBuildDir
  where
    -- The tarballs of the dev packages that the package.json depends on.
    getDevTarballPaths :: Value -> [FilePath]
    getDevTarballPaths packageJson =
      [ FP.normalise $ SP.fromAbsDir waspProjectDir FP.</> tarballPath
      | field <- dependencyFields,
        (packageName, String specifier) <- maybe [] KM.toList (packageJson ^? key field . _Object),
        waspNpmScope `isPrefixOf` Key.toString packageName,
        Just tarballPath <- [stripPrefix "file:" $ T.unpack specifier]
      ]

    -- A tarball names the tarballs it depends on as files in its dir, so we
    -- copy all of them. Returns their file names.
    copyTarballsIntoBuildDir :: FilePath -> IO [FilePath]
    copyTarballsIntoBuildDir tarballDir = do
      let tarballsDirInBuildDir = SP.fromAbsDir $ buildDir </> devTarballsDirInGeneratedAppDir
      tarballFileNames <- filter (".tgz" `isSuffixOf`) <$> SD.listDirectory tarballDir
      SD.createDirectoryIfMissing True tarballsDirInBuildDir
      forM_ tarballFileNames $ \tarballFileName ->
        SD.copyFile (tarballDir FP.</> tarballFileName) (tarballsDirInBuildDir FP.</> tarballFileName)
      return tarballFileNames

    pointRootDependenciesAtCopiedTarballs :: [FilePath] -> Value -> Value
    pointRootDependenciesAtCopiedTarballs tarballFileNames packageJson =
      foldr (\field -> key field . _Object %~ KM.map (_String %~ pointAtCopiedTarball tarballFileNames)) packageJson dependencyFields

    -- The root package's dependencies on the tarballs and the `resolved`
    -- field of each package entry.
    pointLockAtCopiedTarballs :: [FilePath] -> Value -> Value
    pointLockAtCopiedTarballs tarballFileNames lock =
      lock
        & key "packages" . key "" %~ pointRootDependenciesAtCopiedTarballs tarballFileNames
        & key "packages" . _Object %~ KM.map (key "resolved" . _String %~ pointAtCopiedTarball tarballFileNames)

    pointAtCopiedTarball :: [FilePath] -> T.Text -> T.Text
    pointAtCopiedTarball tarballFileNames specifier =
      case filter (\tarballFileName -> ("/" ++ tarballFileName) `isSuffixOf` T.unpack specifier) tarballFileNames of
        tarballFileName : _ | "file:" `T.isPrefixOf` specifier -> T.pack $ tarballSpecifierInDocker tarballFileName
        _notADevTarball -> specifier

    -- The build's package.json lives at `/app` in Docker and the generated
    -- app at `/app/.wasp/out`, like in the Wasp project.
    tarballSpecifierInDocker :: FilePath -> String
    tarballSpecifierInDocker tarballFileName =
      fileSpecifier $ fromRelDir (generatedAppDirInWaspProjectDir </> devTarballsDirInGeneratedAppDir) FP.</> tarballFileName

dependencyFields :: [Key.Key]
dependencyFields = ["dependencies", "devDependencies"]

-- | An npm `file:` specifier. npm wants forward slashes even on Windows, and a
-- backslash would also be an invalid escape once written into JSON.
fileSpecifier :: FilePath -> String
fileSpecifier filePath = "file:" ++ map toForwardSlash filePath
  where
    toForwardSlash '\\' = '/'
    toForwardSlash c = c
