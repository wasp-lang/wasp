module Wasp.Cli.Command.Clean
  ( clean,
  )
where

import Control.Monad.IO.Class (liftIO)
import qualified StrongPath as SP
import Wasp.Cli.Command (Command, require)
import Wasp.Cli.Command.Common (deleteDirectoryIfExistsVerbosely)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import qualified Wasp.Cli.ProjectLock as ProjectLock
import qualified Wasp.Message as Msg
import Wasp.Node.PackageManager (detectProjectPackageManagerOrDefault, makeInstallCommand, showPackageManagerCommand)
import Wasp.Project.Common (dotWaspDirInWaspProjectDir, nodeModulesDirInWaspProjectDir)
import Wasp.Util.TextStyle (styleCode)

clean :: Command ()
clean = ProjectLock.acquireExclusive $ do
  InWaspProject waspProjectDir <- require
  packageManager <- liftIO $ detectProjectPackageManagerOrDefault waspProjectDir

  let dotWaspDir = waspProjectDir SP.</> dotWaspDirInWaspProjectDir
  let nodeModulesDir = waspProjectDir SP.</> nodeModulesDirInWaspProjectDir

  deleteDirectoryIfExistsVerbosely nodeModulesDir
  -- We delete the .wasp dir last because it holds the project lock, so until
  -- it's gone, other Wasp commands can't start working on this project.
  deleteDirectoryIfExistsVerbosely dotWaspDir

  cliSendMessageC
    $ Msg.Info
    $ "\nRun " ++ styleCode (showPackageManagerCommand $ makeInstallCommand packageManager) ++ " to reinstall dependencies."
