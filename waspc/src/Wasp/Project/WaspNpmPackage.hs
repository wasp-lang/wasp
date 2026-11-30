module Wasp.Project.WaspNpmPackage
  ( -- * Versions
    InstalledWaspNpmPackageError (..),
    tryGettingInstalledWaspNpmPackageVersion,
    doesVersionMatchDeclaredVersion,
    WaspNpmPackageDeclaration (..),
    getWaspNpmPackageDeclaration,
    getDeclaredVersion,
  )
where

import Control.Monad.Except (ExceptT (ExceptT), runExceptT)
import Data.Aeson ((.:))
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import Data.List (find, isInfixOf)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import StrongPath (Abs, Dir, File', Path', fromAbsDir)
import qualified StrongPath as SP
import System.Exit (ExitCode (..))
import qualified System.Process as P
import qualified Wasp.ExternalConfig.Npm.PackageJson as PJ
import Wasp.NpmPackageNames (waspNpmPackageName)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import qualified Wasp.SemanticVersion as SV
import Wasp.Util (trim)
import qualified Wasp.Util.IO as IOUtil

data InstalledWaspNpmPackageError
  = WaspNpmPackageNotInstalled
  | BrokenWaspNpmPackage String

tryGettingInstalledWaspNpmPackageVersion :: Path' Abs (Dir WaspProjectDir) -> IO (Either InstalledWaspNpmPackageError SV.Version)
tryGettingInstalledWaspNpmPackageVersion waspProjectDir =
  (>>= parseVersion . _version) <$> readInstalledWaspNpmPackageJson waspProjectDir
  where
    parseVersion = first (BrokenWaspNpmPackage . show) . SV.parseVersion

-- | The fields of the installed \@wasp/wasp's package.json that the CLI reads.
data InstalledWaspNpmPackageJson = InstalledWaspNpmPackageJson
  { _version :: String
  }

instance Aeson.FromJSON InstalledWaspNpmPackageJson where
  parseJSON = Aeson.withObject "package.json" $ \v ->
    InstalledWaspNpmPackageJson
      <$> v .: "version"

readInstalledWaspNpmPackageJson :: Path' Abs (Dir WaspProjectDir) -> IO (Either InstalledWaspNpmPackageError InstalledWaspNpmPackageJson)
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

getDeclaredVersion :: WaspNpmPackageDeclaration -> Maybe String
getDeclaredVersion = \case
  DeclaredInDependencies version -> Just version
  DeclaredInDevDependencies version -> Just version
  NotDeclared -> Nothing
