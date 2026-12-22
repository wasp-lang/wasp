module Wasp.Cli.Command.BuildStart
  ( buildStart,
  )
where

import Control.Monad.Except (throwError)
import System.Exit (ExitCode)
import Wasp.AppSpec (AppSpec)
import Wasp.Cli.Command (Command, CommandError (CommandError), getConsole, require)
import Wasp.Cli.Command.BuildStart.App (buildApp, startApp)
import Wasp.Cli.Command.BuildStart.ArgumentsParser (BuildStartArgs (..), buildStartArgsParser)
import Wasp.Cli.Command.BuildStart.Config (BuildStartConfig (..), makeBuildStartConfig)
import Wasp.Cli.Command.Call (Arguments)
import Wasp.Cli.Command.Compile (analyze)
import Wasp.Cli.Command.Message (cliSendMessageC, runTaskC)
import Wasp.Cli.Command.Require.GeneratedApp (GeneratedAppIsProduction (GeneratedAppIsProduction))
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.ProjectRunConfig (showRunConfigUrls, warnAboutRemovedServerOptions)
import Wasp.Cli.Util.Parser (withArguments)
import Wasp.Job qualified as Job
import Wasp.Message qualified as Msg
import Wasp.Util (checkExitSuccess)

buildStart :: Arguments -> Command ()
buildStart = withArguments buildStartArgsParser $ \args -> do
  ValidNodeAndProjectPackageManager <- require
  GeneratedAppIsProduction _ <- require

  InWaspProject waspProjectDir <- require
  WaspSpecAvailable <- require
  appSpec <- analyze waspProjectDir

  -- TODO: Find a way to easily check we can connect to the DB. We'd like to
  -- throw a clear error if not available. (See #2858)
  --
  -- It is not a big problem right now, because Prisma will fail shortly after
  -- the server starts if the DB is not running anyway, and with a very clear
  -- error message that we print.

  warnAboutRemovedServerOptions (args.serverPort, args.serverUrl)

  config <- makeBuildStartConfig appSpec args waspProjectDir

  buildAndStartApp appSpec config

buildAndStartApp :: AppSpec -> BuildStartConfig -> Command ()
buildAndStartApp appSpec config = do
  console <- getConsole

  runTaskC "Building the app..." "App built." $
    Job.run console.writeRawOutput (Job.prefixWith Job.App $ buildApp config)
      >>= throwOnExitFailure "Building the app failed." "Building the app"

  cliSendMessageC $ Msg.Start "Starting the app..."
  cliSendMessageC
    $ Msg.Info
    $ showRunConfigUrls appSpec config.projectRunConfig

  Job.run console.writeRawOutput (Job.prefixWith Job.App $ startApp config)
    >>= throwOnExitFailure "Starting the app failed." "Running the app"
  where
    throwOnExitFailure :: String -> String -> ExitCode -> Command ()
    throwOnExitFailure errorTitle failedStep =
      either (throwError . CommandError errorTitle) return . checkExitSuccess failedStep
