module Wasp.Project.WaspNpmPackage
  ( -- * Versions
    InstalledWaspNpmPackageError (..),
    describeInstalledWaspNpmPackageError,
    tryGettingInstalledWaspNpmPackageVersion,
    readInstalledWaspNpmPackageJson,
    doesVersionMatchDeclaredVersion,
    WaspNpmPackageDeclaration (..),
    getWaspNpmPackageDeclaration,
    dependsOnDevWaspNpmPackages,
    devTarballFilePattern,

    -- * Scripts
    WaspNpmPackageScript (..),
    waspNpmPackageScriptCommand,
    runWaspNpmPackageScript,
  )
where

import Control.Monad.Except (ExceptT (ExceptT), runExceptT)
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import Data.List (find, isInfixOf, isPrefixOf)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import StrongPath (Abs, Dir, File', Path', fromAbsDir)
import qualified StrongPath as SP
import System.Exit (ExitCode (..))
import qualified System.Process as P
import qualified Wasp.ExternalConfig.Npm.PackageJson as PJ
import Wasp.Generator.NodeCommand (NodeCommand (..))
import Wasp.NpmPackageNames (waspCliNpmPackageName, waspNpmPackageName)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import qualified Wasp.SemanticVersion as SV
import Wasp.Util (trim)
import qualified Wasp.Util.IO as IOUtil
import Wasp.Util.TextStyle (styleCode)

data InstalledWaspNpmPackageError
  = WaspNpmPackageNotInstalled
  | BrokenWaspNpmPackage String

describeInstalledWaspNpmPackageError :: InstalledWaspNpmPackageError -> (String, String)
describeInstalledWaspNpmPackageError = \case
  WaspNpmPackageNotInstalled ->
    ( "Wasp is not installed",
      "Run " ++ styleCode "npm install" ++ " to install it."
    )
  BrokenWaspNpmPackage reason ->
    ( "The installed Wasp is broken",
      "Run " ++ styleCode "npm install" ++ " to reinstall it.\nDetails: " ++ reason
    )

tryGettingInstalledWaspNpmPackageVersion :: Path' Abs (Dir WaspProjectDir) -> IO (Either InstalledWaspNpmPackageError SV.Version)
tryGettingInstalledWaspNpmPackageVersion waspProjectDir =
  (>>= parseVersion . PJ.version) <$> readInstalledWaspNpmPackageJson waspProjectDir
  where
    parseVersion =
      maybe
        (Left $ BrokenWaspNpmPackage "Its package.json has no `version` field.")
        (first (BrokenWaspNpmPackage . show) . SV.parseVersion)

readInstalledWaspNpmPackageJson :: Path' Abs (Dir WaspProjectDir) -> IO (Either InstalledWaspNpmPackageError PJ.PackageJson)
readInstalledWaspNpmPackageJson waspProjectDir = runExceptT $ do
  packageJsonFile <- ExceptT $ resolveWaspNpmPackageJsonPath waspProjectDir
  ExceptT $ first BrokenWaspNpmPackage . Aeson.eitherDecode <$> IOUtil.readFileBytes packageJsonFile

-- | Resolves the installed \@wasp/wasp's package.json through Node,
-- so the CLI sees the same \@wasp/wasp as the project's code.
-- Keep in sync with `resolveWaspNpmPackageJsonPath` in @packages/cli/src/find-project-wasp-cli.ts@.
resolveWaspNpmPackageJsonPath :: Path' Abs (Dir WaspProjectDir) -> IO (Either InstalledWaspNpmPackageError (Path' Abs File'))
resolveWaspNpmPackageJsonPath waspProjectDir = do
  (exitCode, stdout, stderr) <- P.readCreateProcessWithExitCode resolveProcess ""
  return $ case exitCode of
    ExitSuccess -> first (BrokenWaspNpmPackage . show) $ SP.parseAbsFile $ trim stdout
    ExitFailure _
      | "MODULE_NOT_FOUND" `isInfixOf` stderr -> Left WaspNpmPackageNotInstalled
      | otherwise -> Left $ BrokenWaspNpmPackage $ fromMaybe (trim stderr) $ find ("Error" `isInfixOf`) $ lines stderr
  where
    resolveProcess =
      (P.proc "node" ["--print", "require.resolve(" ++ show (waspNpmPackageName ++ "/package.json") ++ ")"])
        { P.cwd = Just $ fromAbsDir waspProjectDir
        }

-- | A declared version that isn't a range, e.g. a `file:` tarball, matches anything.
doesVersionMatchDeclaredVersion :: String -> SV.Version -> Bool
doesVersionMatchDeclaredVersion declaredVersion version =
  either (const True) (SV.isVersionInRange version) (SV.parseRange declaredVersion)

-- | Where the user's package.json lists \@wasp/wasp, if anywhere.
data WaspNpmPackageDeclaration
  = DeclaredInDependencies String
  | DeclaredInDevDependencies String
  | NotDeclared

getWaspNpmPackageDeclaration :: Path' Abs (Dir WaspProjectDir) -> IO (Either String WaspNpmPackageDeclaration)
getWaspNpmPackageDeclaration waspProjectDir =
  findUserPackageJsonFile waspProjectDir >>= \case
    Nothing -> return $ Right NotDeclared
    Just packageJsonFile ->
      fmap getDeclaration <$> PJ.parsePackageJsonFile packageJsonFile
  where
    getDeclaration packageJson =
      case ( M.lookup waspNpmPackageName (PJ.dependencies packageJson),
             M.lookup waspNpmPackageName (PJ.devDependencies packageJson)
           ) of
        (Just version, _) -> DeclaredInDependencies version
        (Nothing, Just version) -> DeclaredInDevDependencies version
        (Nothing, Nothing) -> NotDeclared

-- | TODO(#2262): Once Wasp works with pnpm, the repo's Wasp apps stop
-- depending on dev tarballs, and only projects that the dev CLI creates
-- outside the repo do.
--
-- Whether the project depends on \@wasp/wasp through a `file:` tarball. Only
-- projects that develop Wasp itself do (see @Wasp.Cli.DevWaspNpmPackages@).
dependsOnDevWaspNpmPackages :: PJ.PackageJson -> Bool
dependsOnDevWaspNpmPackages packageJson =
  any
    (maybe False ("file:" `isPrefixOf`) . M.lookup waspNpmPackageName)
    [packageJson.dependencies, packageJson.devDependencies]

-- | Matches the dev tarballs of the Wasp npm packages, which sit next to the
-- package.json of a project that depends on them (see
-- @Wasp.Cli.DevWaspNpmPackages@). Keep in sync with
-- @mise-tasks/build/dev-packages.ts@.
devTarballFilePattern :: String
devTarballFilePattern = ".wasp-dev-*.tgz"

-- | The scripts that the project's Wasp npm packages export for the CLI to run.
data WaspNpmPackageScript
  = WaspSpecAnalyzerScript
  | WaspDeployScript
  | WaspStudioScript

-- | Runs the script from the project's \@wasp/wasp, or from the \@wasp/cli it brings.
-- The scripts must handle `--eval` arguments, which have no script path in `process.argv`.
waspNpmPackageScriptCommand :: WaspNpmPackageScript -> [String] -> NodeCommand WaspProjectDir
waspNpmPackageScriptCommand script args =
  NodeCommand "node" $ ["--input-type=module", "--eval", scriptImport, "--"] ++ args
  where
    scriptImport :: String
    scriptImport = case script of
      WaspSpecAnalyzerScript -> importFromWaspNpmPackage "internal/run-spec"
      WaspDeployScript -> importFromWaspCliNpmPackage "internal/run-deploy"
      WaspStudioScript -> importFromWaspCliNpmPackage "internal/run-studio"

    importFromWaspNpmPackage :: String -> String
    importFromWaspNpmPackage exportName =
      "import " ++ show (waspNpmPackageName ++ "/" ++ exportName) ++ ";"

    -- The project doesn't depend on \@wasp/cli itself, so we resolve it from
    -- where the project's \@wasp/wasp is.
    -- Keep in sync with `findWaspCliFromWaspPackageJson` in @packages/cli/src/find-project-wasp-cli.ts@.
    importFromWaspCliNpmPackage :: String -> String
    importFromWaspCliNpmPackage exportName =
      unwords
        [ "import { createRequire } from \"node:module\";",
          "import { pathToFileURL } from \"node:url\";",
          "const requireFromProject = createRequire(process.cwd() + \"/\");",
          "const requireFromWasp = createRequire(requireFromProject.resolve(" ++ show (waspNpmPackageName ++ "/package.json") ++ "));",
          "await import(pathToFileURL(requireFromWasp.resolve(" ++ show (waspCliNpmPackageName ++ "/" ++ exportName) ++ ")).href);"
        ]

runWaspNpmPackageScript :: Path' Abs (Dir WaspProjectDir) -> WaspNpmPackageScript -> [String] -> IO ExitCode
runWaspNpmPackageScript waspProjectDir script args =
  P.withCreateProcess scriptProcess $ \_ _ _ processHandle -> P.waitForProcess processHandle
  where
    NodeCommand executable executableArgs = waspNpmPackageScriptCommand script args

    -- Attached to this terminal, so Ctrl+C reaches the script, and Wasp waits
    -- for it to exit (see `delegate_ctlc` in
    -- https://hackage.haskell.org/package/process-1.6.17.0/docs/System-Process.html#g:4).
    scriptProcess =
      (P.proc executable executableArgs)
        { P.cwd = Just $ fromAbsDir waspProjectDir,
          P.std_in = P.Inherit,
          P.std_out = P.Inherit,
          P.std_err = P.Inherit,
          P.delegate_ctlc = True
        }
