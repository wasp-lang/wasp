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
import Control.Monad (unless, when, (>=>))
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (String), object, parseJSON, (.:))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Lens (key, _Object, _String)
import Data.Aeson.Types (parseEither)
import Data.List (find, foldl', isPrefixOf, isSuffixOf, stripPrefix)
import qualified Data.Map as M
import Data.Maybe (catMaybes, isJust)
import qualified Data.Text as T
import StrongPath (Abs, Dir, File, File', Path', Rel, basename, fromAbsFile, fromRelFile, parseAbsDir, parseAbsFile, parseRelFile, relfile, (</>))
import qualified StrongPath as SP
import qualified System.Directory as SD
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute)
import qualified Wasp.Cli.PnpmWorkspaceFile as PnpmWorkspaceFile
import qualified Wasp.ExternalConfig.Npm.PackageJson as PJ
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.DockerGenerator (devWaspNpmPackagesDirInGeneratedAppDir)
import Wasp.Node.PackageManager (PackageManager (..), npmPackageManager, pnpmPackageManager)
import Wasp.NpmPackageNames (waspNpmPackageName, waspNpmScope)
import Wasp.Project.Common (WaspProjectDir, generatedAppDirInWaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import Wasp.Project.WaspNpmPackage (dependsOnDevWaspNpmPackages)
import Wasp.Util.IO (copyFile)
import qualified Wasp.Util.IO as IOUtil
import Wasp.Util.InstallMethod (getGlobalInstallationCommand)
import Wasp.Util.Json (readJsonFile, updateJsonFile)
import Wasp.Version (isRunByWaspCliNpmPackage)

{-
Note: the code below is mostly unreviewed dark code. It's dev only plumbing
that should mostly disappear in the future.

Lets Wasp projects run against the Wasp in this repo, before its npm packages
are published. Only the dev Wasp CLI (@waspc/tools/wasp-cli-dev@ and the dev
\@wasp/cli) sets 'devWaspNpmPackagesDirEnvVarName', and only projects that
develop Wasp depend on the unreleased packages, so this does nothing for Wasp
users.

The repo's own Wasp apps are part of its pnpm workspace and depend on
\@wasp/wasp through `workspace:*`. A project outside of the workspace, which
`wasp new` creates with the dev CLI, depends on tarballs instead.
`mise run build:dev-packages` packs the packages into `waspc/.dev-packages/`
(see @mise-tasks/build/dev-packages.ts@) and lists the tarballs in
'devWaspNpmPackagesManifestFile' there. The dev \@wasp/wasp still pins the
registry versions of the packages it brings, so overrides point the package
manager at their tarballs too. For npm:

> "dependencies": {
>   "@wasp/wasp": "file:/repo/waspc/.dev-packages/wasp-wasp-0.27.0.tgz"
> },
> "overrides": {
>   "@wasp/cli": "file:/repo/waspc/.dev-packages/wasp-cli-0.27.0.tgz",
>   ...
> }

With the env var set, `wasp new` points the new project at the tarballs. A
Docker image can't reach the workspace or the tarballs, so for both kinds of
projects `wasp build` copies the tarballs into Docker's build context.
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

-- | Only for a dev Wasp CLI ('isDevWaspCli'). Points the new project at the
-- dev tarballs: its dependency on \@wasp/wasp, and an override for each
-- package \@wasp/wasp brings, since the dev \@wasp/wasp still pins their
-- registry versions. The overrides go into package.json, except for pnpm,
-- which only reads them from its workspace file.
pointProjectAtDevWaspNpmPackages :: PackageManager -> Path' Abs (Dir WaspProjectDir) -> IO ()
pointProjectAtDevWaspNpmPackages packageManager projectDir = do
  tarballs <- findDevWaspNpmPackageTarballs
  findUserPackageJsonFile projectDir
    >>= mapM_ (updateJsonFile (pointAtTarballs tarballs) >=> either (ioError . userError) return)
  when (packageManager == pnpmPackageManager) $ do
    let pnpmWorkspaceFile = projectDir </> [relfile|pnpm-workspace.yaml|]
    doesWorkspaceFileExist <- IOUtil.doesFileExist pnpmWorkspaceFile
    settings <- if doesWorkspaceFileExist then T.unpack <$> IOUtil.readFileStrict pnpmWorkspaceFile else return ""
    IOUtil.writeFile pnpmWorkspaceFile $
      PnpmWorkspaceFile.appendOverrides
        [(name, absTarballFileSpecifier tarball) | (name, tarball) <- dependencyTarballs tarballs]
        settings
  where
    pointAtTarballs :: DevWaspNpmPackageTarballs -> Value -> Value
    pointAtTarballs tarballs packageJson = foldl' pointFieldAtTarball packageJson (fieldsWithTarballs tarballs)

    fieldsWithTarballs :: DevWaspNpmPackageTarballs -> [(DevTarballField, Path' Abs File')]
    fieldsWithTarballs tarballs =
      (DevTarballField "dependencies" waspNpmPackageName, waspTarball tarballs)
        : [ (DevTarballField "overrides" name, tarball)
          | packageManager /= pnpmPackageManager,
            (name, tarball) <- dependencyTarballs tarballs
          ]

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

-- | The Wasp packages that the package.json depends on (\@wasp/wasp, and e.g.
-- \@wasp/test-utils) or overrides.
devTarballFields :: Value -> [DevTarballField]
devTarballFields packageJson =
  [ DevTarballField sectionName waspPackageName
  | sectionName <- ["dependencies", "devDependencies", "overrides"],
    waspPackageName <- getWaspPackageNamesIn sectionName
  ]
  where
    getWaspPackageNamesIn :: String -> [PJ.PackageName]
    getWaspPackageNamesIn sectionName =
      filter (waspNpmScope `isPrefixOf`) $
        maybe [] (map Key.toString . KM.keys) (packageJson ^? key (Key.fromString sectionName) . _Object)

-- | Docker's build context is `.wasp/out/`, so we copy the tarballs into it,
-- where the Dockerfile picks them up, and point the build's package.json and
-- npm's lock at the copies. The copies have the same bytes, so `npm ci` still
-- finds the lock in sync. We only know how to point npm's lock at the copies,
-- so the other package managers install without one.
--
-- Only for a dev Wasp CLI ('isDevWaspCli'). Does nothing for a project that
-- doesn't depend on the unreleased packages (see 'dependsOnDevWaspNpmPackages').
-- Reads the tarballs from the project's package.json. A project of the repo's
-- pnpm workspace names none there, so it gets them from the dev packages dir.
prepareDevWaspNpmPackagesForDockerBuild ::
  PackageManager ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir GeneratedAppDir) ->
  Path' Abs (File packageJson) ->
  IO (Either String ())
prepareDevWaspNpmPackagesForDockerBuild packageManager waspProjectDir buildDir packageJsonInBuildDir = runExceptT $ do
  packageJson <- maybe (throwError "Couldn't read package.json in the build dir.") return =<< liftIO (readJsonFile packageJsonInBuildDir)
  parsedPackageJson <- either (throwError . ("Couldn't read package.json in the build dir: " ++)) return $ parseEither parseJSON packageJson
  when (dependsOnDevWaspNpmPackages parsedPackageJson) $ do
    let tarballsDirInBuildDir = buildDir </> devWaspNpmPackagesDirInGeneratedAppDir
    fieldsWithTarballs <- liftIO $ catMaybes <$> mapM (findFieldWithTarball packageJson) (devTarballFields packageJson)
    liftIO $ SD.createDirectoryIfMissing True $ SP.fromAbsDir tarballsDirInBuildDir
    copiedTarballs <- liftIO $ mapM (copyTarball tarballsDirInBuildDir) fieldsWithTarballs
    ExceptT $ updateJsonFile (\json -> foldl' pointFieldAtCopiedTarball json copiedTarballs) packageJsonInBuildDir
    if packageManager == npmPackageManager
      then ExceptT $ updateJsonFile (pointLockAtCopiedTarballs (map snd copiedTarballs)) npmLockfileInBuildDir
      else liftIO $ mapM_ (IOUtil.deleteFileIfExists . (buildDir </>) . SP.castRel) packageManager.lockfiles
    when (packageManager == pnpmPackageManager) $ liftIO $ pointPnpmOverridesAtCopiedTarballs tarballsDirInBuildDir
  where
    npmLockfileInBuildDir :: Path' Abs File'
    npmLockfileInBuildDir = buildDir </> [relfile|package-lock.json|]

    -- pnpm only reads overrides from its workspace file, so that is where a
    -- pnpm project points the packages that \@wasp/wasp brings at their
    -- tarballs (see 'pointProjectAtDevWaspNpmPackages'). The build's workspace
    -- file gets them from the manifest next to the project's tarballs.
    pointPnpmOverridesAtCopiedTarballs :: Path' Abs (Dir d) -> IO ()
    pointPnpmOverridesAtCopiedTarballs tarballsDirInBuildDir = do
      tarballs <- findDevWaspNpmPackageTarballs
      copiedTarballs <- mapM (traverse $ copyTarballFile tarballsDirInBuildDir) (dependencyTarballs tarballs)
      doesWorkspaceFileExist <- IOUtil.doesFileExist pnpmWorkspaceFileInBuildDir
      settings <- if doesWorkspaceFileExist then T.unpack <$> IOUtil.readFileStrict pnpmWorkspaceFileInBuildDir else return ""
      IOUtil.writeFile pnpmWorkspaceFileInBuildDir
        $ PnpmWorkspaceFile.appendOverrides [(name, tarballSpecifierInDocker tarball) | (name, tarball) <- copiedTarballs]
        $ PnpmWorkspaceFile.removeTopLevelKey "overrides" settings

    pnpmWorkspaceFileInBuildDir :: Path' Abs File'
    pnpmWorkspaceFileInBuildDir = buildDir </> [relfile|pnpm-workspace.yaml|]

    copyTarballFile :: Path' Abs (Dir d) -> Path' Abs File' -> IO (Path' Abs File')
    copyTarballFile tarballsDirInBuildDir srcTarball = do
      let dstTarball = tarballsDirInBuildDir </> basename srcTarball
      copyFile srcTarball dstTarball
      return dstTarball

    getField :: DevTarballField -> Value -> Maybe T.Text
    getField field json =
      json ^? key (Key.fromString $ section field) . key (Key.fromString $ packageName field) . _String

    setField :: DevTarballField -> T.Text -> Value -> Value
    setField field specifier json =
      json & key (Key.fromString $ section field) . key (Key.fromString $ packageName field) . _String .~ specifier

    findFieldWithTarball :: Value -> DevTarballField -> IO (Maybe (DevTarballField, Path' Abs File'))
    findFieldWithTarball json field = do
      tarball <- findTarball field json
      return $ (,) field <$> tarball

    findTarball :: DevTarballField -> Value -> IO (Maybe (Path' Abs File'))
    findTarball field json = case T.unpack <$> getField field json of
      Just specifier
        | Just tarballPath <- stripPrefix "file:" specifier ->
            Just
              <$> if isAbsolute tarballPath
                then parseAbsFile tarballPath
                else (waspProjectDir </>) <$> parseRelFile tarballPath
        | "workspace:" `isPrefixOf` specifier -> Just <$> findWorkspacePackageTarball (packageName field)
      _notADevPackage -> return Nothing

    findWorkspacePackageTarball :: PJ.PackageName -> IO (Path' Abs File')
    findWorkspacePackageTarball name = do
      tarballs <- findDevWaspNpmPackageTarballs
      maybe (ioError $ userError $ "There is no dev tarball of " ++ name ++ ". Run `mise run build:dev-packages`.") return $
        lookup name ((waspNpmPackageName, waspTarball tarballs) : dependencyTarballs tarballs)

    copyTarball :: Path' Abs (Dir d) -> (DevTarballField, Path' Abs File') -> IO (DevTarballField, Path' Abs File')
    copyTarball tarballsDirInBuildDir (field, srcTarball) =
      (,) field <$> copyTarballFile tarballsDirInBuildDir srcTarball

    pointFieldAtCopiedTarball :: Value -> (DevTarballField, Path' Abs File') -> Value
    pointFieldAtCopiedTarball json (field, tarball) =
      setField field (T.pack $ tarballSpecifierInDocker tarball) json

    -- The build's package.json lives at `/app` in Docker and the generated
    -- app at `/app/.wasp/out`, like in the Wasp project.
    tarballSpecifierInDocker :: Path' Abs File' -> String
    tarballSpecifierInDocker tarball =
      tarballFileSpecifier $ fromRelFile $ generatedAppDirInWaspProjectDir </> devWaspNpmPackagesDirInGeneratedAppDir </> basename tarball

    -- The root package's dependencies on the tarballs and the `resolved`
    -- field of each package entry.
    pointLockAtCopiedTarballs :: [Path' Abs File'] -> Value -> Value
    pointLockAtCopiedTarballs tarballs lock =
      lock
        & rewriteRootSection "dependencies"
        & rewriteRootSection "devDependencies"
        & key "packages" . _Object %~ KM.map (key "resolved" . _String %~ rewriteSpecifier)
      where
        rewriteRootSection :: Key.Key -> Value -> Value
        rewriteRootSection sectionName =
          key "packages" . key "" . key sectionName . _Object %~ KM.map (_String %~ rewriteSpecifier)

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
