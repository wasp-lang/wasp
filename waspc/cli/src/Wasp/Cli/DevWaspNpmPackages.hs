module Wasp.Cli.DevWaspNpmPackages
  ( devWaspNpmPackagesDirEnvVarName,
    devWaspNpmPackagesManifestFile,
    isDevWaspCli,
    checkDirectlyRunWaspCanCreateProjects,
    pointProjectAtDevWaspNpmPackages,
    prepareDevWaspNpmPackagesForDockerBuild,
  )
where

import Control.Exception (SomeException)
import Control.Lens (at, non, (%~), (&), (.~), (?~), (^?))
import Control.Monad (unless, (>=>))
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (String), object, (.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Lens (key, _Object, _String)
import Data.List (find, foldl', isPrefixOf, isSuffixOf, stripPrefix)
import qualified Data.Map as M
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Text as T
import StrongPath (Abs, Dir, File, File', Path', Rel, basename, fromAbsFile, fromRelFile, parseAbsDir, parseAbsFile, parseRelFile, reldir, relfile, (</>))
import qualified StrongPath as SP
import qualified System.Directory as SD
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute)
import qualified Wasp.ExternalConfig.Npm.PackageJson as PJ
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.WaspLibs.Common (LibsRootDir, libsRootDirInGeneratedAppDir)
import Wasp.NpmPackageNames (waspNpmPackageName, waspNpmScope)
import Wasp.Project.Common (WaspProjectDir, generatedAppDirInWaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import Wasp.Util.IO (copyFile)
import qualified Wasp.Util.IO as IOUtil
import Wasp.Util.InstallMethod (getGlobalInstallationCommand)
import Wasp.Util.Json (readJsonFile, updateJsonFile)
import Wasp.Version (isRunByWaspCliNpmPackage)

{-
Note: the code below is mostly unreviewed dark code. It's dev only plumbing
that should mostly disappear in the future.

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
'devWaspNpmPackagesManifestFile' there. The repo's apps depend on the
tarballs. The dev \@wasp/wasp still pins the registry versions of the packages
it brings, so `overrides` point npm at their tarballs too:

> "dependencies": {
>   "@wasp/wasp": "file:../../waspc/.dev-packages/wasp-wasp-0.27.0.tgz"
> },
> "overrides": {
>   "@wasp/cli": "file:../../waspc/.dev-packages/wasp-cli-0.27.0.tgz",
>   ...
> }

With the env var set, `wasp new` writes the tarballs into the new project. For
a project that depends on the tarballs, `wasp build` copies them into Docker's
build context.
-}

data DevWaspNpmPackageTarballs = DevWaspNpmPackageTarballs
  { waspTarball :: Path' Abs File',
    -- | By package name, for each package \@wasp/wasp brings.
    dependencyTarballs :: [(PJ.PackageName, Path' Abs File')]
  }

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
-- the tarball of \@wasp/wasp and of each package it brings.
devWaspNpmPackagesManifestFile :: Path' (Rel d) File'
devWaspNpmPackagesManifestFile = [relfile|dev-packages.json|]

-- | Only for a dev Wasp CLI ('isDevWaspCli'). Fails when the dir has no valid
-- 'devWaspNpmPackagesManifestFile'.
findDevWaspNpmPackageTarballs :: IO DevWaspNpmPackageTarballs
findDevWaspNpmPackageTarballs =
  getDevWaspNpmPackagesDir
    >>= maybe (ioError $ userError $ devWaspNpmPackagesDirEnvVarName ++ " is not set.") readDevWaspNpmPackageTarballs

readDevWaspNpmPackageTarballs :: Path' Abs (Dir DevWaspNpmPackagesDir) -> IO DevWaspNpmPackageTarballs
readDevWaspNpmPackageTarballs devPackagesDir = do
  doesManifestExist <- IOUtil.doesFileExist manifestFile
  unless doesManifestExist $ failWith "does not exist."
  manifest <- IOUtil.readFileBytes manifestFile >>= either (failWith . ("is not valid: " ++)) return . Aeson.eitherDecode
  either (failWith . ("lists an invalid tarball: " ++) . show) return $
    DevWaspNpmPackageTarballs
      <$> tarballIn (_waspTarball manifest)
      <*> traverse (traverse tarballIn) (M.toList $ _dependencyTarballs manifest)
  where
    manifestFile = devPackagesDir </> devWaspNpmPackagesManifestFile

    tarballIn :: FilePath -> Either SomeException (Path' Abs File')
    tarballIn = fmap (devPackagesDir </>) . parseRelFile

    failWith :: String -> IO a
    failWith reason = ioError $ userError $ fromAbsFile manifestFile ++ " " ++ reason ++ " Run `mise run build:dev-packages`."

-- | The 'devWaspNpmPackagesManifestFile' as `mise run build:dev-packages`
-- writes it. Tarball file names are relative to the dev packages dir.
data DevWaspNpmPackagesManifest = DevWaspNpmPackagesManifest
  { _waspTarball :: FilePath,
    _dependencyTarballs :: M.Map PJ.PackageName FilePath
  }

instance Aeson.FromJSON DevWaspNpmPackagesManifest where
  parseJSON = Aeson.withObject "dev-packages.json" $ \v ->
    DevWaspNpmPackagesManifest
      <$> v .: "waspTarball"
      <*> v .: "dependencyTarballs"

-- | Only for a dev Wasp CLI ('isDevWaspCli'). Points the new project's
-- package.json at the dev tarballs: its dependency on \@wasp/wasp, and an
-- override for each package \@wasp/wasp brings, since the dev \@wasp/wasp still
-- pins their registry versions.
pointProjectAtDevWaspNpmPackages :: Path' Abs (Dir WaspProjectDir) -> IO ()
pointProjectAtDevWaspNpmPackages projectDir = do
  tarballs <- findDevWaspNpmPackageTarballs
  findUserPackageJsonFile projectDir
    >>= mapM_ (updateJsonFile (pointAtTarballs tarballs) >=> either (ioError . userError) return)
  where
    pointAtTarballs :: DevWaspNpmPackageTarballs -> Value -> Value
    pointAtTarballs tarballs packageJson = foldl' pointFieldAtTarball packageJson (fieldsWithTarballs tarballs)

    fieldsWithTarballs :: DevWaspNpmPackageTarballs -> [(DevTarballField, Path' Abs File')]
    fieldsWithTarballs tarballs =
      (DevTarballField "dependencies" waspNpmPackageName, waspTarball tarballs)
        : [(DevTarballField "overrides" name, tarball) | (name, tarball) <- dependencyTarballs tarballs]

    pointFieldAtTarball :: Value -> (DevTarballField, Path' Abs File') -> Value
    pointFieldAtTarball packageJson (field, tarball) =
      packageJson
        & _Object . at (Key.fromString $ section field) . non (object []) . _Object . at (Key.fromString $ packageName field)
          ?~ String (T.pack $ absTarballFileSpecifier tarball)

-- | A package.json field that can point at a dev tarball, e.g.
-- `dependencies.@wasp/wasp` or `overrides.@wasp/cli`.
data DevTarballField = DevTarballField
  { section :: String,
    packageName :: PJ.PackageName
  }

-- | The dependency on \@wasp/wasp, and the override of each Wasp package that
-- the package.json overrides.
devTarballFields :: Value -> [DevTarballField]
devTarballFields packageJson =
  DevTarballField "dependencies" waspNpmPackageName
    : map (DevTarballField "overrides") overriddenWaspPackageNames
  where
    overriddenWaspPackageNames =
      filter (waspNpmScope `isPrefixOf`) $
        maybe [] (map Key.toString . KM.keys) (packageJson ^? key "overrides" . _Object)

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
-- same bytes, so `npm ci` still finds the lock in sync.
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
  let fieldsWithTarballs =
        mapMaybe
          (\field -> (,) field <$> getTarballPath (getField field packageJson))
          (devTarballFields packageJson)
  unless (null fieldsWithTarballs) $ do
    let tarballsDirInBuildDir = buildDir </> devTarballsDirInGeneratedAppDir
    liftIO $ SD.createDirectoryIfMissing True $ SP.fromAbsDir tarballsDirInBuildDir
    copiedTarballs <- liftIO $ mapM (copyTarball tarballsDirInBuildDir) fieldsWithTarballs
    ExceptT $ updateJsonFile (\json -> foldl' pointFieldAtCopiedTarball json copiedTarballs) packageJsonInBuildDir
    ExceptT $ updateJsonFile (pointLockAtCopiedTarballs (map snd copiedTarballs)) packageLockJsonInBuildDir
  where
    getField :: DevTarballField -> Value -> Maybe T.Text
    getField field json =
      json ^? key (Key.fromString $ section field) . key (Key.fromString $ packageName field) . _String

    setField :: DevTarballField -> T.Text -> Value -> Value
    setField field specifier json =
      json & key (Key.fromString $ section field) . key (Key.fromString $ packageName field) . _String .~ specifier

    getTarballPath :: Maybe T.Text -> Maybe FilePath
    getTarballPath specifier = specifier >>= stripPrefix "file:" . T.unpack

    copyTarball :: Path' Abs (Dir d) -> (DevTarballField, FilePath) -> IO (DevTarballField, Path' Abs File')
    copyTarball tarballsDirInBuildDir (field, tarballPath) = do
      srcTarball <-
        if isAbsolute tarballPath
          then parseAbsFile tarballPath
          else (waspProjectDir </>) <$> parseRelFile tarballPath
      let dstTarball = tarballsDirInBuildDir </> basename srcTarball
      copyFile srcTarball dstTarball
      return (field, dstTarball)

    pointFieldAtCopiedTarball :: Value -> (DevTarballField, Path' Abs File') -> Value
    pointFieldAtCopiedTarball json (field, tarball) =
      setField field (T.pack $ tarballSpecifierInDocker tarball) json

    -- The build's package.json lives at `/app` in Docker and the generated
    -- app at `/app/.wasp/out`, like in the Wasp project.
    tarballSpecifierInDocker :: Path' Abs File' -> String
    tarballSpecifierInDocker tarball =
      tarballFileSpecifier $ fromRelFile $ generatedAppDirInWaspProjectDir </> devTarballsDirInGeneratedAppDir </> basename tarball

    -- The root dependency on @wasp/wasp and the `resolved` field of each
    -- package entry.
    pointLockAtCopiedTarballs :: [Path' Abs File'] -> Value -> Value
    pointLockAtCopiedTarballs tarballs lock =
      lock
        & key "packages" . key "" . key "dependencies" . key (Key.fromString waspNpmPackageName) . _String %~ rewriteSpecifier
        & key "packages" . _Object %~ KM.map (key "resolved" . _String %~ rewriteSpecifier)
      where
        rewriteSpecifier specifier =
          maybe specifier (T.pack . tarballSpecifierInDocker) $ find (pointsAt specifier) tarballs

        pointsAt specifier tarball =
          "file:" `T.isPrefixOf` specifier
            && ("/" ++ fromRelFile (basename tarball)) `isSuffixOf` T.unpack specifier

absTarballFileSpecifier :: Path' Abs File' -> String
absTarballFileSpecifier = tarballFileSpecifier . fromAbsFile

-- | An npm `file:` specifier for a tarball. npm wants forward slashes even on
-- Windows, and a backslash would also be an invalid escape once written into JSON.
tarballFileSpecifier :: FilePath -> String
tarballFileSpecifier tarballPath = "file:" ++ map toForwardSlash tarballPath
  where
    toForwardSlash '\\' = '/'
    toForwardSlash c = c
