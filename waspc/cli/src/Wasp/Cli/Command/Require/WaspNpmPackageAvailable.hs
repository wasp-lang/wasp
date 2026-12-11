module Wasp.Cli.Command.Require.WaspNpmPackageAvailable
  ( WaspNpmPackageAvailable (WaspNpmPackageAvailable),
  )
where

import Control.Monad (unless, when)
import Control.Monad.Error.Class (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Data (Typeable)
import StrongPath (Abs, Dir, Path', (</>))
import Wasp.Cli.Command (Command, CommandError (CommandError), Requirable (checkRequirement), require)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.DevWaspNpmPackages (isDevWaspCli, syncDevWaspNpmPackagesIntoProject)
import qualified Wasp.Message as Msg
import Wasp.NpmPackageNames (waspCliNpmPackageName, waspNpmPackageName)
import Wasp.Project.Common (WaspProjectDir, nodeModulesDirInWaspProjectDir)
import Wasp.Project.WaspNpmPackage
  ( InstalledWaspNpmPackageError (..),
    WaspNpmPackageDeclaration (..),
    doesVersionMatchDeclaredVersion,
    getWaspNpmPackageDeclaration,
    tryGettingInstalledWaspNpmPackageVersion,
  )
import qualified Wasp.SemanticVersion as SV
import qualified Wasp.Util.IO as IOUtil
import Wasp.Util.TextStyle (styleCode)
import Wasp.Version (getWaspCliNpmPackageVersion, isRunByWaspCliNpmPackage)

-- | Requires that:
-- * Wasp project's package.json has \@wasp/wasp in its `dependencies`.
-- * That Node resolves an installed \@wasp/wasp from the project.
-- * That the installed \@wasp/wasp satisfies the declared version.
-- * That the installed \@wasp/wasp and this CLI have the same version.
--
-- For CLI flow details, see @packages/cli/src/bin.ts@.
data WaspNpmPackageAvailable = WaspNpmPackageAvailable deriving (Typeable)

instance Requirable WaspNpmPackageAvailable where
  checkRequirement = do
    InWaspProject waspProjectDir <- require
    ValidNodeAndProjectPackageManager <- require

    cliVersion <- liftIO getWaspCliNpmPackageVersion
    isDev <- liftIO isDevWaspCli
    when isDev $ syncDevWaspNpmPackages waspProjectDir
    declaredVersion <- getDeclaredWaspNpmPackageVersion waspProjectDir cliVersion
    installedVersion <- getInstalledWaspNpmPackageVersion waspProjectDir

    unless (doesVersionMatchDeclaredVersion declaredVersion installedVersion)
      $ throwError
      $ staleInstallError declaredVersion installedVersion

    when (cliVersion /= installedVersion) $ do
      isRunByNpmPackage <- liftIO isRunByWaspCliNpmPackage
      throwError $
        if isRunByNpmPackage
          then waspNpmPackageVersionMismatchError installedVersion cliVersion
          else directRunError cliVersion installedVersion

    return WaspNpmPackageAvailable
    where
      -- A dev Wasp CLI keeps the dev tarballs in the project current (see
      -- "Wasp.Cli.DevWaspNpmPackages").
      syncDevWaspNpmPackages :: Path' Abs (Dir WaspProjectDir) -> Command ()
      syncDevWaspNpmPackages waspProjectDir = do
        haveDevPackagesChanged <- liftIO $ syncDevWaspNpmPackagesIntoProject waspProjectDir
        areDepsInstalled <- liftIO $ IOUtil.doesDirectoryExist $ waspProjectDir </> nodeModulesDirInWaspProjectDir
        when (haveDevPackagesChanged && areDepsInstalled)
          $ cliSendMessageC
          $ Msg.Warning "The dev Wasp packages changed"
          $ "The installed ones are old. To install the new ones, run "
            ++ styleCode "mise run reinstall-dev-wasp-app-deps"
            ++ "."

      staleInstallError :: String -> SV.Version -> CommandError
      staleInstallError declaredVersion installedVersion =
        outOfDateError $
          "The package.json asks for "
            ++ styleCode (waspNpmPackageName ++ " " ++ declaredVersion)
            ++ ", but node_modules has "
            ++ styleCode (waspNpmPackageName ++ " " ++ show installedVersion)
            ++ "."

      waspNpmPackageVersionMismatchError :: SV.Version -> SV.Version -> CommandError
      waspNpmPackageVersionMismatchError installedVersion cliVersion =
        outOfDateError $
          "node_modules has "
            ++ styleCode (waspNpmPackageName ++ " " ++ show installedVersion)
            ++ ", but "
            ++ styleCode (waspCliNpmPackageName ++ " " ++ show cliVersion)
            ++ "."

      outOfDateError :: String -> CommandError
      outOfDateError reason =
        CommandError "The installed Wasp is out of date" $
          reason ++ " Run " ++ styleCode "npm install" ++ " to update it."

      -- Only the \@wasp/cli npm package hands over to the project's Wasp.
      directRunError :: SV.Version -> SV.Version -> CommandError
      directRunError cliVersion installedVersion =
        CommandError "Wasp version mismatch" $
          "This project uses Wasp "
            ++ show installedVersion
            ++ ", but you ran the Wasp binary "
            ++ show cliVersion
            ++ " directly. Run "
            ++ styleCode "npm run wasp -- <command>"
            ++ " instead."

getDeclaredWaspNpmPackageVersion :: Path' Abs (Dir WaspProjectDir) -> SV.Version -> Command String
getDeclaredWaspNpmPackageVersion waspProjectDir cliVersion =
  liftIO (getWaspNpmPackageDeclaration waspProjectDir) >>= \case
    Left parseError -> throwError $ CommandError "Couldn't read package.json" parseError
    Right (DeclaredInDependencies version) -> return version
    Right (DeclaredInDevDependencies _) -> throwError inDevDependenciesError
    Right NotDeclared -> throwError notADependencyError
  where
    notADependencyError :: CommandError
    notADependencyError =
      CommandError
        "Wasp is not a dependency of this project"
        $ "Add "
          ++ styleCode ("\"" ++ waspNpmPackageName ++ "\": \"" ++ show cliVersion ++ "\"")
          ++ " to the "
          ++ styleCode "dependencies"
          ++ " in your "
          ++ styleCode "package.json"
          ++ " and run "
          ++ styleCode "npm install"
          ++ ". If you're upgrading from Wasp 0.26, follow the migration guide: "
          ++ "https://wasp.sh/docs/0.27/migration-guide#depend-on-wasp"

    inDevDependenciesError :: CommandError
    inDevDependenciesError =
      CommandError "Wasp is a dev dependency of this project" $
        "Move "
          ++ styleCode waspNpmPackageName
          ++ " from "
          ++ styleCode "devDependencies"
          ++ " to "
          ++ styleCode "dependencies"
          ++ " in your "
          ++ styleCode "package.json"
          ++ ". It brings your app's runtime dependencies."

getInstalledWaspNpmPackageVersion :: Path' Abs (Dir WaspProjectDir) -> Command SV.Version
getInstalledWaspNpmPackageVersion waspProjectDir =
  liftIO (tryGettingInstalledWaspNpmPackageVersion waspProjectDir) >>= \case
    Right version -> return version
    Left WaspNpmPackageNotInstalled -> throwError notInstalledError
    Left (BrokenWaspNpmPackage reason) -> throwError $ brokenInstallError reason
  where
    notInstalledError :: CommandError
    notInstalledError =
      CommandError "Wasp is not installed" $
        "Run " ++ styleCode "npm install" ++ " to install it."

    brokenInstallError :: String -> CommandError
    brokenInstallError reason =
      CommandError "The installed Wasp is broken" $
        "Run "
          ++ styleCode "npm install"
          ++ " to reinstall it.\nDetails: "
          ++ reason
