module Wasp.Cli.Command.CreateNewProject.InstallDependencies
  ( installProjectDependencies,
  )
where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Control.Monad.Except (ExceptT (ExceptT), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Functor ((<&>))
import Data.Text qualified as T
import Data.Void (Void, absurd)
import StrongPath (Abs, Dir, Path')
import System.Exit (ExitCode (..))
import Wasp.Job qualified as Job
import Wasp.Node.PackageManager (PackageManager, PackageManagerCommand (..), makeInstallCommand, showPackageManagerCommand)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Reporter (Reporter, runTaskWithStatusReport)
import Wasp.Util (checkExitSuccess, secondsToMicroSeconds)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)

-- | Installs the project's dependencies with the package manager, and reports
-- progress while it runs.
installProjectDependencies :: Reporter -> WriteOutput -> PackageManager -> Path' Abs (Dir WaspProjectDir) -> IO (Either String ())
installProjectDependencies reporter writeOutput packageManager projectDir =
  runExceptT
    $ runTaskWithStatusReport
      reporter
      ("Running `" ++ shownInstallCommand ++ "`...")
      ("Successfully completed `" ++ shownInstallCommand ++ "`.")
    $ ExceptT
    $ Job.run writeOutput (Job.prefixWith Job.Wasp $ installDependenciesAndReport installCommand projectDir)
      <&> checkExitSuccess "Project setup"
  where
    shownInstallCommand = showPackageManagerCommand installCommand
    installCommand = makeInstallCommand packageManager

installDependenciesAndReport :: PackageManagerCommand -> Path' Abs (Dir WaspProjectDir) -> Job.Job ExitCode
installDependenciesAndReport installCommand projectDir =
  either absurd id
    <$> Job.race
      reportInstallationProgress
      ( Job.fromProc
          $ Job.setCwd projectDir
          $ Job.proc installCommand.executable installCommand.arguments
      )

reportInstallationProgress :: Job.Job Void
reportInstallationProgress =
  forever $ mapM_ reportMessage possibleMessages
  where
    reportMessage message = do
      liftIO $ threadDelay $ secondsToMicroSeconds 5
      Job.emitOutput Stdout $ T.append message "\n"
      liftIO $ threadDelay $ secondsToMicroSeconds 5

    possibleMessages =
      [ "Still installing npm dependencies!",
        "Installation going great - we'll get there soon!",
        "The installation is taking a while, but we'll get there!",
        "Yup, still not done installing.",
        "We're getting closer and closer, everything will be installed soon!",
        "Still waiting for the installation to finish? You should! We got too far to give up now!",
        "You've been waiting so patiently, just wait a little longer (for the installation to finish)..."
      ]
