module Wasp.Cli.Command.Require.ValidNodeAndPackageManager
  ( ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager),
    ValidNodeAndInvokingPackageManager (ValidNodeAndInvokingPackageManager),
  )
where

import Control.Monad.Error.Class (throwError)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Data (Typeable)
import Data.Either (fromRight)
import Wasp.Cli.Command (Command, CommandError (CommandError), Requirable (checkRequirement), require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Node.PackageManager
  ( PackageManager,
    UnsupportedPackageManager,
    defaultPackageManager,
    detectInvokingPackageManager,
    detectProjectPackageManager,
    getUnsupportedPackageManagerErrorMessage,
    npmPackageManager,
  )
import qualified Wasp.Node.Version as NodeVersion

-- | For commands that run in a Wasp project.
--
-- Require that Wasp supports the project's package manager, and that it and
-- the Node.js installed on the user's machine meet Wasp's version requirements.
-- Any command that runs Node.js (compilation, running the generated app,
-- Prisma, the @deploy@/@studio@ packages, ...) should require this so the user
-- gets a clear error early on.
data ValidNodeAndProjectPackageManager = ValidNodeAndProjectPackageManager deriving (Typeable)

instance Requirable ValidNodeAndProjectPackageManager where
  checkRequirement = do
    InWaspProject waspProjectDir <- require
    _ <- liftIO (detectProjectPackageManager waspProjectDir) >>= validateNodeAndPackageManager
    return ValidNodeAndProjectPackageManager

-- | For commands that run outside of a Wasp project.
--
-- Like 'ValidNodeAndProjectPackageManager', but for e.g. @wasp new@.
-- The package manager is the one that started the Wasp CLI, or a default
-- one if unknown, like if it was invoked with global Wasp CLI.
newtype ValidNodeAndInvokingPackageManager = ValidNodeAndInvokingPackageManager PackageManager deriving (Typeable)

instance Requirable ValidNodeAndInvokingPackageManager where
  checkRequirement =
    ValidNodeAndInvokingPackageManager
      <$> (liftIO detectInvokingSupportedPackageManager >>= validateNodeAndPackageManager)
    where
      -- TODO: Temporary. Fail on an unsupported invoking package manager once
      -- Wasp supports more than pnpm. Until then that would also fail for
      -- anything that runs Wasp from a script of another package manager,
      -- like our own CI.
      detectInvokingSupportedPackageManager =
        Right . fromRight defaultPackageManager <$> detectInvokingPackageManager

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
