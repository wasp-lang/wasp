module Wasp.Cli.Command.Require.ValidNodeAndPackageManager
  ( ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager),
    ValidNodeAndInvokingPackageManager (ValidNodeAndInvokingPackageManager),
    checkNodeAndPackageManagerVersions,
  )
where

import Control.Monad.Error.Class (throwError)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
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
import Wasp.Node.Version qualified as NodeVersion

-- | For commands that run in a Wasp project.
--
-- Require that Wasp supports the project's package manager, and that it and
-- the Node.js installed on the user's machine meet Wasp's version requirements.
-- Any command that runs Node.js (compilation, running the generated app,
-- Prisma, the @deploy@/@studio@ packages, ...) should require this so the user
-- gets a clear error early on.
newtype ValidNodeAndProjectPackageManager = ValidNodeAndProjectPackageManager PackageManager

instance Requirable ValidNodeAndProjectPackageManager where
  checkRequirement = do
    InWaspProject waspProjectDir <- require
    ValidNodeAndProjectPackageManager
      <$> (liftIO (detectProjectPackageManager waspProjectDir) >>= validateNodeAndPackageManager)

-- | For commands that run outside of a Wasp project.
--
-- Like 'ValidNodeAndProjectPackageManager', but for e.g. @wasp new@.
-- The package manager is the one that started the Wasp CLI, or a default
-- one if unknown, like if it was invoked with global Wasp CLI.
newtype ValidNodeAndInvokingPackageManager = ValidNodeAndInvokingPackageManager PackageManager

instance Requirable ValidNodeAndInvokingPackageManager where
  checkRequirement =
    ValidNodeAndInvokingPackageManager
      <$> (liftIO detectInvokingPackageManager >>= validateNodeAndPackageManager)

validateNodeAndPackageManager :: Either UnsupportedPackageManager PackageManager -> Command PackageManager
validateNodeAndPackageManager = \case
  Left unsupportedPackageManager ->
    throwError
      $ CommandError "Unsupported package manager"
      $ getUnsupportedPackageManagerErrorMessage unsupportedPackageManager
  Right packageManager -> packageManager <$ checkNodeAndPackageManagerVersions packageManager

-- | For a package manager that Wasp didn't detect, like the one the user
-- chose with @wasp new --package-manager@.
checkNodeAndPackageManagerVersions :: PackageManager -> Command ()
checkNodeAndPackageManagerVersions packageManager =
  liftIO (runExceptT $ mapM_ ExceptT versionChecks)
    >>= either (throwError . CommandError "Node.js or package manager requirement not met") return
  where
    versionChecks =
      NodeVersion.checkUserNodeMeetsWaspRequirements
        -- TODO: Decide the minimum versions of pnpm and Bun.
        : [NodeVersion.checkUserNpmMeetsWaspRequirements | packageManager == npmPackageManager]
