module Wasp.Cli.Command.Install
  ( install,
    installIO,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import StrongPath (Abs, Dir, Path')
import Wasp.Cli.Command (Command, getConsole, require, singleProblemError)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.ProjectLock qualified as ProjectLock
import Wasp.Generator.NpmInstall (installProjectNpmDependencies)
import Wasp.NodePackageFFI (InstallablePackage (WaspSpecPackage), ensurePackageIsAtInstallationPathInProject)
import Wasp.Project.Common (WaspProjectDir)

-- | Standalone `wasp install` command: copies @wasp/spec and runs npm install.
install :: Command ()
install = ProjectLock.acquireExclusive $ do
  ValidNodeAndProjectPackageManager <- require
  InWaspProject waspProjectDir <- require
  console <- getConsole
  liftIO (installIO console waspProjectDir)
    >>= either
      (throwError . singleProblemError "Couldn't install npm dependencies")
      return

installIO :: Console -> Path' Abs (Dir WaspProjectDir) -> IO (Either String ())
installIO console waspProjectDir = do
  ensurePackageIsAtInstallationPathInProject waspProjectDir WaspSpecPackage
  installProjectNpmDependencies console.reporter console.writeRawOutput waspProjectDir
