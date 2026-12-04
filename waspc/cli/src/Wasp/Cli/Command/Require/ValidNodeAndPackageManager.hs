module Wasp.Cli.Command.Require.ValidNodeAndPackageManager
  ( ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager),
    ValidNodeAndInvokingPackageManager (ValidNodeAndInvokingPackageManager),
  )
where

import Control.Monad.Error.Class (throwError)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Data (Typeable)
import Wasp.Cli.Command (Command, CommandError (CommandError), Requirable (checkRequirement), require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Node.PackageManager
  ( PackageManager,
    UnsupportedPackageManager,
    detectInvokingPackageManager,
    detectProjectPackageManager,
    getUnsupportedPackageManagerErrorMessage,
    npmPackageManager,
  )
import qualified Wasp.Node.Version as NodeVersion

-- | For commands that run in a Wasp project. Require that Wasp supports the
-- project's package manager, and that it and the Node.js installed on the
-- user's machine meet Wasp's version requirements. Any command that runs
-- Node.js (compilation, running the generated app, Prisma, the deploy/studio
-- packages, ...) should require this so the user gets a clear error early on.
data ValidNodeAndProjectPackageManager = ValidNodeAndProjectPackageManager deriving (Typeable)

instance Requirable ValidNodeAndProjectPackageManager where
  checkRequirement = do
    InWaspProject waspProjectDir <- require
    _ <- liftIO (detectProjectPackageManager waspProjectDir) >>= validateNodeAndPackageManager
    return ValidNodeAndProjectPackageManager

-- | Like 'ValidNodeAndProjectPackageManager', but for commands that run
-- outside of a Wasp project, e.g. `wasp new`. There the package manager is
-- the one that started Wasp.
newtype ValidNodeAndInvokingPackageManager = ValidNodeAndInvokingPackageManager PackageManager deriving (Typeable)

instance Requirable ValidNodeAndInvokingPackageManager where
  checkRequirement =
    ValidNodeAndInvokingPackageManager <$> (liftIO detectInvokingPackageManager >>= validateNodeAndPackageManager)

validateNodeAndPackageManager :: Either UnsupportedPackageManager PackageManager -> Command PackageManager
validateNodeAndPackageManager = \case
  Left unsupportedPackageManager ->
    throwError
      $ CommandError "Unsupported package manager"
      $ getUnsupportedPackageManagerErrorMessage unsupportedPackageManager
  Right packageManager ->
    liftIO (runExceptT $ mapM_ ExceptT $ getVersionChecks packageManager) >>= \case
      Left errorMsg ->
        throwError $ CommandError "Node.js or package manager requirement not met" errorMsg
      Right () -> return packageManager
  where
    getVersionChecks packageManager =
      NodeVersion.checkUserNodeMeetsWaspRequirements
        -- TODO: Decide the minimum versions of the other package managers
        -- before Wasp supports them.
        : [NodeVersion.checkUserNpmMeetsWaspRequirements | packageManager == npmPackageManager]
