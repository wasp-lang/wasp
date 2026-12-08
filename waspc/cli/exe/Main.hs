module Main where

import Control.Concurrent (threadDelay)
import qualified Control.Concurrent.Async as Async
import qualified Control.Exception as E
import Control.Monad (void)
import Control.Monad.Except (throwError)
import Data.Char (isSpace)
import Data.List (intercalate)
import Data.String (fromString)
import Main.Utf8 (withUtf8)
import System.Environment (getArgs)
import qualified System.Environment as Env
import System.Exit (exitFailure)
import Wasp.Cli.Command (Command, CommandError (..), runCommand)
import Wasp.Cli.Command.BashCompletion (bashCompletion, printBashCompletionInstruction)
import Wasp.Cli.Command.Build (build)
import Wasp.Cli.Command.BuildStart (buildStart)
import qualified Wasp.Cli.Command.Call as Command.Call
import Wasp.Cli.Command.Clean (clean)
import Wasp.Cli.Command.Compile (compileCommand)
import Wasp.Cli.Command.CreateNewProject (createNewProject)
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (availableStarterTemplates)
import qualified Wasp.Cli.Command.Db.Migrate as Command.Db.Migrate
import qualified Wasp.Cli.Command.Db.Reset as Command.Db.Reset
import qualified Wasp.Cli.Command.Db.Seed as Command.Db.Seed
import qualified Wasp.Cli.Command.Db.Start as Command.Db.Start
import qualified Wasp.Cli.Command.Db.Studio as Command.Db.Studio
import Wasp.Cli.Command.Deploy (deploy)
import Wasp.Cli.Command.Deps (deps)
import Wasp.Cli.Command.Dev (dev)
import Wasp.Cli.Command.Dockerfile (printDockerfile)
import Wasp.Cli.Command.Doctor (doctor)
import Wasp.Cli.Command.Install (install)
import Wasp.Cli.Command.Message (cliSendMessageC, cliWriteLineC, cliWriteRawOutputC)
import Wasp.Cli.Command.News (news)
import Wasp.Cli.Command.Show (showCommand)
import Wasp.Cli.Command.Studio (studio)
import qualified Wasp.Cli.Command.Telemetry as Telemetry
import Wasp.Cli.Command.Uninstall (uninstall)
import Wasp.Cli.Console (Console (..), newConsoleViaShell)
import Wasp.Cli.Shell (Shell, newStdShell)
import Wasp.Cli.TerminationSignals (handleTerminationSignalsLikeInterrupt)
import Wasp.Cli.Util.Parser (withArguments)
import qualified Wasp.Message as Msg
import Wasp.Util (indent)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.InstallMethod (getInstallationCommand, legacyVersionsNote)
import qualified Wasp.Util.TextStyle as TextStyle
import Wasp.Version (waspVersion)

main :: IO ()
main = withUtf8 $ do
  shell <- newStdShell
  console <- newConsoleViaShell shell Stdout
  runWaspCli shell console `E.catch` handleInternalErrors console

runWaspCli :: Shell -> Console -> IO ()
runWaspCli shell console = do
  -- So that Wasp also cleans up after itself (e.g. stops the processes it
  -- started) when it's stopped with SIGTERM (process managers, `kill`) or
  -- SIGHUP (closed terminal), and not only with Ctrl+C.
  handleTerminationSignalsLikeInterrupt

  args <- getArgs
  let commandCall = case args of
        [] -> Command.Call.Help
        [helpArg] | isHelpArg helpArg -> Command.Call.Help
        ("new" : newArgs) -> Command.Call.New newArgs
        ("dev" : devArgs) -> Command.Call.Dev devArgs
        ("start" : startArgs) -> Command.Call.DeprecatedStart startArgs
        ["clean"] -> Command.Call.Clean
        ["install"] -> Command.Call.Install
        ["compile"] -> Command.Call.Compile
        ("db" : dbArgs) -> Command.Call.Db dbArgs
        ("uninstall" : uninstallArgs) -> Command.Call.Uninstall uninstallArgs
        ["version"] -> Command.Call.Version
        ["doctor"] -> Command.Call.Doctor
        ["build"] -> Command.Call.Build
        ("build" : "start" : buildStartArgs) -> Command.Call.BuildStart buildStartArgs
        ["telemetry"] -> Command.Call.Telemetry
        ["deps"] -> Command.Call.Deps
        ["dockerfile"] -> Command.Call.Dockerfile
        ("show" : showArgs) -> Command.Call.Show showArgs
        ["news"] -> Command.Call.News
        ("studio" : studioArgs) -> Command.Call.Studio studioArgs
        ["completion"] -> Command.Call.PrintBashCompletionInstruction
        ["completion:list"] -> Command.Call.BashCompletionListCommands
        ("deploy" : deployArgs) -> Command.Call.Deploy deployArgs
        _unknownCommand -> Command.Call.Unknown args

  telemetryThread <- Async.async $ runCommand console $ Telemetry.considerSendingData commandCall

  setDefaultCliEnvVars

  case commandCall of
    Command.Call.New newArgs -> runCommand console $ createNewProject newArgs
    Command.Call.Dev devArgs -> runCommand console $ dev devArgs
    Command.Call.DeprecatedStart startArgs ->
      runCommand console $ warnDeprecatedCommand "wasp start" "wasp dev" >> dev startArgs
    Command.Call.Clean -> runCommand console clean
    Command.Call.Install -> runCommand console install
    Command.Call.Compile -> runCommand console compileCommand
    Command.Call.Db dbArgs -> dbCli console dbArgs
    Command.Call.Version -> runCommand console printVersion
    Command.Call.Doctor -> runCommand console doctor
    Command.Call.Studio studioArgs -> runCommand console $ studio studioArgs
    Command.Call.Uninstall uninstallArgs -> runCommand console $ uninstall uninstallArgs
    Command.Call.Build -> runCommand console build
    Command.Call.BuildStart buildStartArgs -> runCommand console $ buildStart buildStartArgs
    Command.Call.Telemetry -> runCommand console Telemetry.telemetry
    Command.Call.Deps -> runCommand console deps
    Command.Call.Dockerfile -> runCommand console printDockerfile
    Command.Call.Show showArgs -> do
      -- The command's stdout holds its result, which another program might
      -- read, so everything Wasp says to the user goes to stderr.
      --
      -- FIXME: No other command does this. `newConsoleViaShell` takes a
      -- stream and `runWaspCli` takes the shell only because of it. Once we
      -- decide where the messages of every command go (stdout or stderr),
      -- remove both arguments.
      stderrConsole <- newConsoleViaShell shell Stderr
      runCommand stderrConsole $ showCommand showArgs
    Command.Call.News -> runCommand console news
    Command.Call.PrintBashCompletionInstruction -> runCommand console printBashCompletionInstruction
    Command.Call.BashCompletionListCommands -> runCommand console bashCompletion
    Command.Call.Deploy deployArgs -> runCommand console $ deploy deployArgs
    Command.Call.Help -> runCommand console printUsage
    Command.Call.Unknown unknownArgs -> runCommand console $ throwUnknownCommandError unknownArgs "wasp help"
  -- If sending of telemetry data is still not done 1 second since command finished, abort it.
  -- We also make sure here to catch all errors that might get thrown and silence them.
  void $ Async.race (threadDelaySeconds 1) (Async.waitCatch telemetryThread)
  where
    threadDelaySeconds =
      let microsecondsInASecond = 1000000
       in threadDelay . (* microsecondsInASecond)

handleInternalErrors :: Console -> E.ErrorCall -> IO ()
handleInternalErrors console e = do
  console.writeRawOutput Stdout . fromString . (++ "\n") $ "\nInternal Wasp error (bug in the compiler):\n" ++ indent 2 (show e)
  exitFailure

warnDeprecatedCommand :: String -> String -> Command ()
warnDeprecatedCommand deprecatedCommand newCommand =
  cliSendMessageC
    $ Msg.Warning "Deprecated command"
    $ "`" ++ deprecatedCommand ++ "` is deprecated and will be removed in a future version of Wasp. Use `" ++ newCommand ++ "` instead."

isHelpArg :: String -> Bool
isHelpArg arg = arg `elem` ["help", "--help", "-h"]

-- | Sets env variables that are visible to the commands run by the CLI.
-- For example, we can use this to hide update messages by tools like Prisma.
-- The env variables are visible to our CLI and any child processes spawned by it.
-- The env variables won't be set in the terminal session after the CLI exits.
setDefaultCliEnvVars :: IO ()
setDefaultCliEnvVars = do
  mapM_ (uncurry Env.setEnv) cliEnvVars
  where
    cliEnvVars :: [(String, String)]
    cliEnvVars =
      [ ("PRISMA_HIDE_UPDATE_MESSAGE", "true")
      ]

throwUnknownCommandError :: [String] -> String -> Command a
throwUnknownCommandError unknownArgs helpCommand = throwError $ CommandError errorTitle errorMessage
  where
    errorTitle = "Unknown command `" ++ unwords unknownArgs ++ "`"
    errorMessage = "Run `" ++ helpCommand ++ "` to see the available commands."

{- ORMOLU_DISABLE -}
printUsage :: Command ()
printUsage =
  cliWriteLineC $
    unlines
      [ TextStyle.styleTitle "USAGE",
              "  wasp <command> [command-args]",
              "",
        TextStyle.styleTitle "COMMANDS",
        TextStyle.styleTitle "  GENERAL",
        cmd   "    new [<name>] [args]   Creates a new Wasp project. Run it without arguments for interactive mode.",
              "      OPTIONS:",
              "        -t|--template <template-name>",
              "           Available starter templates are: " <> intercalate ", " (map show availableStarterTemplates) <> ".",
              "",
        cmd   "    help                  Prints this help message.",
        cmd   "    version               Prints current version of CLI.",
        cmd   "    doctor                Checks your machine for Wasp requirements (Node.js, Docker, ...).",
        cmd   "    completion            Prints help on bash completion.",
        cmd   "    uninstall [--force]   Removes Wasp from your system.",
        TextStyle.styleTitle "  IN PROJECT",
        cmd   "    dev [--client-port <port>] [--server-port <port>] [--client-url <url>] [--server-url <url>]",
              "        [--db-port <port>] [--db-image <image>] [--db-volume-mount-path <path>]",
              "                          Runs Wasp app in development mode, watching for file changes.",
              "                          Starts the managed development database if the app needs it and it isn't running.",
              "                          Optionally specify the ports the client and the server run on.",
              "                          If not specified, Wasp picks the first free port when the default one is taken.",
              "                          Optionally specify the URLs the client and the server are reachable at,",
              "                          if they differ from http://localhost:<port> (e.g. a LAN hostname or an HTTPS tunnel).",
        cmd   "    db <db-cmd> [args]    Executes a database command. Run 'wasp db help' for more info.",
        cmd   "    install               Sets up all internal Wasp npm dependencies and runs npm install.",
        cmd   "    clean                 Deletes the generated app, all cached artifacts, and the node_modules dir.",
              "                          Wasp equivalent of 'have you tried closing and opening it again?'.",
        cmd   "    compile               Compiles your Wasp project and reports any errors, without running it.",
        cmd   "    build                 Generates the full web app, ready for deployment.",
        cmd   "    build start [args]    Previews the built production app locally.",
        cmd   "    deploy                Deploys your Wasp app to cloud hosting providers.",
        cmd   "    telemetry             Prints telemetry status.",
        cmd   "    deps                  Prints the dependencies that Wasp uses in your project.",
        cmd   "    dockerfile            Prints the contents of the Wasp generated Dockerfile.",
        cmd   "    show spec [--json]    Prints an overview of your app: routes, pages, queries, actions, and more.",
        cmd   "    show build [--json]   Prints information about your app's current build.",
        cmd   "    studio [--port <port>]",
              "                          (experimental) GUI for inspecting your Wasp app.",
              "                          If the port is not specified, Wasp picks a free port.",
        cmd   "    news                  Read the latest Wasp-related news.",
              "",
        TextStyle.styleTitle "EXAMPLES",
              "  wasp new MyApp",
              "  wasp dev",
              "  wasp db migrate-dev",
              "",
        TextStyle.applyStyles [TextStyle.Green]   "Docs:" ++ " https://wasp.sh/docs",
        TextStyle.applyStyles [TextStyle.Magenta] "Discord (chat):" ++ " https://discord.gg/rzdnErX",
        TextStyle.applyStyles [TextStyle.Cyan]    "Newsletter:" ++ " https://wasp.sh/#signup"
      ]
{- ORMOLU_ENABLE -}

printVersion :: Command ()
printVersion = do
  cliWriteLineC $ show waspVersion
  cliWriteRawOutputC Stderr . (++ "\n") $
    unlines
      [ "",
        "If you wish to install/switch to the latest version of Wasp, do:",
        indent 2 $ getInstallationCommand Nothing,
        "",
        "If you want a specific x.y.z version of Wasp, do:",
        indent 2 $ getInstallationCommand $ Just "x.y.z",
        legacyVersionsNote,
        "",
        "Check https://github.com/wasp-lang/wasp/releases for the list of valid versions, including the latest one."
      ]

-- TODO: maybe extract to a separate module, e.g. DbCli.hs?
dbCli :: Console -> [String] -> IO ()
dbCli console args = case args of
  [] -> runCommand console printDbUsage
  [helpArg] | isHelpArg helpArg -> runCommand console printDbUsage
  -- These commands don't require an existing and running database.
  "start" : startArgs -> runCommand console $ Command.Db.Start.start startArgs
  -- These commands require an existing and running database.
  "reset" : resetArgs -> runCommand console $ withArguments Command.Db.Reset.resetArgsParser Command.Db.Reset.reset resetArgs
  "migrate-dev" : optionalMigrateArgs -> runCommand console $ withArguments Command.Db.Migrate.migrateArgsParser Command.Db.Migrate.migrateDev optionalMigrateArgs
  "seed" : seedArgs -> runCommand console $ withArguments Command.Db.Seed.seedArgsParser Command.Db.Seed.seed seedArgs
  "studio" : studioArgs -> runCommand console $ withArguments Command.Db.Studio.studioArgsParser Command.Db.Studio.studio studioArgs
  _unknownDbCommand -> runCommand console $ throwUnknownCommandError args "wasp db help"

{- ORMOLU_DISABLE -}
printDbUsage :: Command ()
printDbUsage =
  cliWriteLineC $
    unlines
      [ TextStyle.styleTitle "USAGE",
              "  wasp db <command> [command-args]",
              "",
        TextStyle.styleTitle "COMMANDS",
        cmd $ intercalate "\n" [
              "  start [--db-port <port>] [--db-image <image>] [--db-volume-mount-path <path>]",
              "                               Starts managed development database for you.",
              "                               Optionally specify a custom port, Docker image, or Docker volume mount path.",
              "                               If the port is not specified, Wasp picks the first free port when the default one is taken."
        ],
        cmd   "  reset [args]                 Drops all data and tables from development database and re-applies all migrations.",
        cmd   "  seed [name]                  Executes a db seed function (specified via app.db.seeds).",
              "                               If there are multiple seeds, you can specify a seed to execute by providing its name,",
              "                               or if not then you will be asked to provide the name interactively.",
        cmd $ intercalate "\n" [
              "  migrate-dev                  Ensures dev database corresponds to the current state of schema(entities):",
              "                                 - Generates a new migration if there are changes in the schema.",
              "                                 - Applies any pending migrations to the database either using the",
              "                                   supplied migration name or asking for one.",
              "    OPTIONS:",
              "      --name [migration-name]",
              "      --create-only"
        ],
        cmd $ intercalate "\n" [
              "  studio [--port <port>]       GUI for inspecting your database.",
              "                               If the port is not specified, Wasp picks a free port."
        ],
              "",
              "  reset, seed, migrate-dev and studio start the managed dev database if it isn't running,",
              "  and stop it when they finish. They accept the same options as start for it:",
              "  [--db-port <port>] [--db-image <image>] [--db-volume-mount-path <path>]",
              "",
        TextStyle.styleTitle "EXAMPLES",
              "  wasp db migrate-dev",
              "  wasp db migrate-dev --name \"Added User entity\"",
              "  wasp db migrate-dev --create-only",
              "  wasp db studio",
              "  wasp db start --db-port 8080"
      ]
{- ORMOLU_ENABLE -}

cmd :: String -> String
cmd = mapFirstWord (TextStyle.applyStyles [TextStyle.Yellow, TextStyle.Bold])

mapFirstWord :: (String -> String) -> String -> String
mapFirstWord f s = beforeFirstWord ++ f firstWord ++ afterFirstWord
  where
    (beforeFirstWord, firstWordAndAfter) = span isSpace s
    (firstWord, afterFirstWord) = break isSpace firstWordAndAfter
