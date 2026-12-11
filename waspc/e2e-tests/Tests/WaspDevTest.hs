module Tests.WaspDevTest (waspDevTest) where

import Control.Monad.Reader (ask, asks)
import qualified Data.Text as T
import NeatInterpolation (trimming)
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    WaspProjectContext (..),
    appendToPrismaFile,
    assertCommandFails,
    createTestWaspProject,
    inTestWaspProjectDir,
    removeReportedDevDbVolume,
    replaceMainWaspTsFile,
    reportedDevDbContainerId,
    setWaspDbToPSQL,
    skipIfDockerDisabled,
    waitUntil,
    waitUntilReportedDevDbContainerIsRemoved,
    waitUntilReportedDevDbIsReady,
    waspCliCompile,
    waspCliDev,
    waspCliShowStatus,
    waspCliShowStatusJson,
    writeToFile,
    (~&&),
    (~|),
  )
import StrongPath (fromAbsDir, relfile, (</>))
import Test (Test (..), TestCase (..))
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Version (waspVersion)

waspDevTest :: Test
waspDevTest =
  Test
    "wasp-dev"
    [ TestCase
        "fail-outside-project"
        (return [waspCliDevFails]),
      TestCase
        "succeed-uncompiled-project"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $
                runWaspDevAndStopIt "INT" (makeTestPorts 31000)
                  ++ [ return $ assertDirectoryExists ".wasp",
                       return $ assertDirectoryExists "node_modules"
                     ]
            ]
        ),
      TestCase
        "succeed-compiled-project"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $
                waspCliCompile
                  : runWaspDevAndStopIt "INT" (makeTestPorts 31010)
            ]
        ),
      TestCase
        "stop-on-sigterm"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $ runWaspDevAndStopIt "TERM" (makeTestPorts 31030)
            ]
        ),
      TestCase
        "stop-on-sighup"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $ runWaspDevAndStopIt "HUP" (makeTestPorts 31040)
            ]
        ),
      TestCase
        -- Closing the terminal sends SIGHUP to all the processes in it, not
        -- just to Wasp, so each of them reacts to it on its own.
        "stop-on-terminal-hangup"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ startWaspInBackgroundInOwnProcessGroup terminalHangupTestPorts,
                  return $ waitUntilAppIsListening terminalHangupTestPorts,
                  return "kill -HUP \"-$WASP_DEV_PID\"",
                  return $ waitUntilWaspExits "Wasp didn't stop after SIGHUP.",
                  return $
                    waitUntil
                      30
                      "! ps -A -o pgid= | grep -qw \"$WASP_DEV_PID\""
                      "Some of the processes Wasp started kept running after SIGHUP."
                ]
            ]
        ),
      TestCase
        "start-and-stop-postgresql-dev-db"
        ( skipIfDockerDisabled . sequence $
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $
                setWaspDbToPSQL
                  : runWaspDevAndStopIt "INT" (makeTestPorts 31060)
                  ++ [ return assertWaspStartedDevDb,
                       return $
                         waitUntilReportedDevDbContainerIsRemoved
                           waspDevLogFile
                           "The dev database container was left behind after Wasp stopped.",
                       removeReportedDevDbVolume waspDevLogFile
                     ]
            ]
        ),
      TestCase
        "fail-when-web-app-crashes"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ startWaspInBackground crashTestPorts,
                  return $ waitUntilAppIsListening crashTestPorts,
                  return crashWebApp,
                  return $ waitUntilWaspExits "Wasp didn't stop after the web app crashed.",
                  return "! wait \"$WASP_DEV_PID\"",
                  return $ "grep -q 'Web app failed' " ++ waspDevLogFile,
                  return $ waitUntilAppStopsListening crashTestPorts
                ]
            ]
        ),
      TestCase
        "serve-updated-routes-after-spec-change"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ startWaspInBackground specChangeTestPorts,
                  return $ waitUntilAppIsListening specChangeTestPorts,
                  -- Vite has to load the module before the change, so that
                  -- we check that it doesn't keep serving the cached one.
                  return $ waitUntilRoutesModuleHas "RootRoute",
                  replaceMainWaspTsFile mainWaspTsWithSecondRoute,
                  return $ waitUntilRoutesModuleHas "SecondRoute"
                ]
            ]
        ),
      TestCase
        "connect-server-to-moved-dev-db"
        ( skipIfDockerDisabled . sequence $
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ setWaspDbToPSQL,
                  -- Wasp only gives the server a Prisma client if there are models.
                  appendToPrismaFile prismaTaskModel,
                  writeDbCheckApiFile,
                  replaceMainWaspTsFile mainWaspTsWithDbCheckApi,
                  return $ startDevDbInBackground movedDbTestPorts.dbPort,
                  startWaspInBackground movedDbTestPorts,
                  return $ waitUntilAppIsListening movedDbTestPorts,
                  return assertWaspDidntStartDevDb,
                  return waitUntilServerQueriesDb,
                  -- E.g. the user restarted the database on another port.
                  return stopDevDb,
                  return $ startDevDbInBackground movedDbPort,
                  -- Saving a file that doesn't affect the server recompiles the
                  -- app, which finds the database on its new port, so Wasp
                  -- restarts the server with the new database URL.
                  return "touch README.md",
                  return waitUntilServerQueriesDb,
                  return $ stopWaspWithSignal "INT",
                  return stopDevDb,
                  removeReportedDevDbVolume devDbLogFile
                ]
            ]
        ),
      TestCase
        "show-status-while-running-and-after-crash"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ startWaspInBackgroundInOwnProcessGroup showStatusTestPorts,
                  return $ waitUntilAppIsListening showStatusTestPorts,
                  waspCliShowStatus,
                  assertShowStatusJsonMatchesRunningSession,
                  -- Kill with SIGKILL so `dev-status.json` is left behind on disk.
                  return "kill -KILL \"-$WASP_DEV_PID\"",
                  return $ waitUntilWaspExits "Wasp didn't stop after SIGKILL.",
                  return "[ -f .wasp/dev-status.json ]",
                  assertCommandFails waspCliShowStatus
                ]
            ]
        )
    ]
  where
    waspCliDevFails :: ShellCommand
    waspCliDevFails = "! $WASP_CLI_CMD dev"

    assertDirectoryExists :: FilePath -> ShellCommand
    assertDirectoryExists dirFilePath = "[ -d '" ++ dirFilePath ++ "' ]"

    crashTestPorts :: TestPorts
    crashTestPorts = makeTestPorts 31020

    terminalHangupTestPorts :: TestPorts
    terminalHangupTestPorts = makeTestPorts 31050

    assertWaspStartedDevDb :: ShellCommand
    assertWaspStartedDevDb = "grep -q 'Starting a PostgreSQL dev database' " ++ waspDevLogFile

    -- Otherwise the server could pass the checks by using Wasp's own database
    -- instead of the one we move.
    assertWaspDidntStartDevDb :: ShellCommand
    assertWaspDidntStartDevDb = "! " ++ assertWaspStartedDevDb

    specChangeTestPorts :: TestPorts
    specChangeTestPorts = makeTestPorts 31080

    showStatusTestPorts :: TestPorts
    showStatusTestPorts = makeTestPorts 31100

    assertShowStatusJsonMatchesRunningSession :: ShellCommandBuilder WaspProjectContext ShellCommand
    assertShowStatusJsonMatchesRunningSession =
      (~| jqAssertion) <$> waspCliShowStatusJson
      where
        jqAssertion =
          "jq -e --argjson lockPid \"$(jq .pid .wasp/.projectlock)\" '"
            ++ ".pid == $lockPid"
            ++ " and .generatedApp == \"UpToDate\""
            ++ " and .server.status == \"Running\""
            ++ " and .server.upToDate == true"
            ++ " and .database.status == \"UpToDate\""
            ++ " and .urls.client == \"http://localhost:"
            ++ show showStatusTestPorts.clientPort
            ++ "/\""
            ++ " and .urls.server == \"http://localhost:"
            ++ show showStatusTestPorts.serverPort
            ++ "\"'"

    waitUntilRoutesModuleHas :: String -> ShellCommand
    waitUntilRoutesModuleHas routeName =
      waitUntil
        120
        ( "curl -s http://localhost:"
            ++ show (clientPort specChangeTestPorts)
            ++ "/@wasp/routes.tsx | grep -q "
            ++ routeName
        )
        ("The dev server didn't serve " ++ routeName ++ " in the routes module.")

    mainWaspTsWithSecondRoute :: T.Text
    mainWaspTsWithSecondRoute =
      [trimming|
        import { app, page, route } from "@wasp/spec";
        import { MainPage } from "./src/MainPage" with { type: "ref" };

        export default app({
          name: "specChange",
          title: "Spec change",
          wasp: { version: "$textWaspVersion" },
          spec: [
            route("RootRoute", "/", page(MainPage)),
            route("SecondRoute", "/second", page(MainPage)),
          ],
        });
      |]

    movedDbTestPorts :: TestPorts
    movedDbTestPorts = makeTestPorts 31090

    -- Test cases' first ports are 10 apart, so no other test case uses it.
    movedDbPort :: Int
    movedDbPort = movedDbTestPorts.dbPort + 1

    -- Starts the dev database the way the user would, with `wasp db start`, so
    -- that `wasp dev` uses it instead of starting its own.
    startDevDbInBackground :: Int -> ShellCommand
    startDevDbInBackground dbPort =
      ("rm -f " ++ devDbLogFile)
        ~&& ("{ $WASP_CLI_CMD db start --db-port " ++ show dbPort ++ " > " ++ devDbLogFile ++ " 2>&1 & }")
        ~&& waitUntilReportedDevDbIsReady devDbLogFile

    -- Stopping the container also stops the `wasp db start` that runs it.
    stopDevDb :: ShellCommand
    stopDevDb =
      ("docker stop " ++ reportedDevDbContainerId devDbLogFile ++ " > /dev/null")
        ~&& waitUntilReportedDevDbContainerIsRemoved devDbLogFile "The dev database container wasn't removed after it stopped."

    -- Outside the project dir, so that writing to it doesn't trigger Wasp's
    -- file watcher.
    devDbLogFile :: FilePath
    devDbLogFile = "../wasp-db-start.log"

    waitUntilServerQueriesDb :: ShellCommand
    waitUntilServerQueriesDb =
      waitUntil
        120
        ("curl -sf http://localhost:" ++ show movedDbTestPorts.serverPort ++ "/db-check > /dev/null")
        "The server couldn't query the dev database."

    prismaTaskModel :: T.Text
    prismaTaskModel =
      [trimming|
        model Task {
          id Int @id @default(autoincrement())
        }
      |]

    writeDbCheckApiFile :: ShellCommandBuilder WaspProjectContext ShellCommand
    writeDbCheckApiFile = do
      context <- ask
      writeToFile
        (context.waspProjectDir </> [relfile|src/dbCheck.ts|])
        [trimming|
          import { prisma } from "wasp/server";
          import { type DbCheck } from "wasp/server/api";

          export const dbCheck: DbCheck = async (_req, res) => {
            try {
              await prisma.$$queryRaw`SELECT 1`;
              res.send("ok");
            } catch {
              res.status(503).send("The server couldn't query the database.");
            }
          };
        |]

    mainWaspTsWithDbCheckApi :: T.Text
    mainWaspTsWithDbCheckApi =
      [trimming|
        import { api, app, page, route } from "@wasp/spec";
        import { dbCheck } from "./src/dbCheck" with { type: "ref" };
        import { MainPage } from "./src/MainPage" with { type: "ref" };

        export default app({
          name: "movedDb",
          title: "Moved database",
          wasp: { version: "$textWaspVersion" },
          spec: [
            route("RootRoute", "/", page(MainPage)),
            api("GET", "/db-check", dbCheck),
          ],
        });
      |]

    textWaspVersion :: T.Text
    textWaspVersion = T.pack . show $ waspVersion

    -- Kills the Vite dev server of this test case's project.
    crashWebApp :: ShellCommand
    crashWebApp = "pkill -KILL -f \"$PWD/node_modules/.bin/vite\""

-- | Runs `wasp dev` in the background until the app is up, and then stops
-- it with the given signal (e.g. @INT@). Checks that Wasp stops the processes
-- it started, by checking that they stop listening on the app's ports
-- afterwards.
--
-- We send the signal only to Wasp, and not to its whole process group like
-- Ctrl+C in a terminal would, so that it's Wasp's job to stop the processes it
-- started.
runWaspDevAndStopIt :: String -> TestPorts -> [ShellCommandBuilder WaspProjectContext ShellCommand]
runWaspDevAndStopIt signal ports =
  [ startWaspInBackground ports,
    return $ waitUntilAppIsListening ports,
    return $ stopWaspWithSignal signal,
    return $ waitUntilAppStopsListening ports
  ]

-- | Sends the given signal (e.g. @INT@) to Wasp, and waits until it exits.
--
-- `$WASP_DEV_PID` might not be Wasp's own PID (e.g. when `$WASP_CLI_CMD` is a
-- wrapper script), so we read it from the project lock file instead.
stopWaspWithSignal :: String -> ShellCommand
stopWaspWithSignal signal =
  ("kill -" ++ signal ++ " \"$(jq .pid .wasp/.projectlock)\"")
    ~&& waitUntilWaspExits ("Wasp didn't stop after SIG" ++ signal ++ ".")

-- | The ports of a test case. Each test case uses its own, so they can run in
-- parallel.
data TestPorts = TestPorts
  { clientPort :: Int,
    serverPort :: Int,
    dbPort :: Int
  }

-- | Gives a test case the three consecutive ports starting at the given one.
makeTestPorts :: Int -> TestPorts
makeTestPorts firstPort =
  TestPorts
    { clientPort = firstPort,
      serverPort = firstPort + 1,
      dbPort = firstPort + 2
    }

-- | Stores the PID of the background process in `$WASP_DEV_PID`.
startWaspInBackground :: TestPorts -> ShellCommandBuilder WaspProjectContext ShellCommand
startWaspInBackground ports = do
  stopAppOnExit <- stopAppOnExitTrap ports
  devCommand <- waspCliDevWithPorts ports
  return $
    stopAppOnExit
      ~&& ("{ " ++ devCommand ++ " > " ++ waspDevLogFile ++ " 2>&1 & }")
      ~&& "WASP_DEV_PID=$!"

-- | Like 'startWaspInBackground', but in a new process group, like a terminal
-- would do. The process group's ID is the same as `$WASP_DEV_PID`.
startWaspInBackgroundInOwnProcessGroup :: TestPorts -> ShellCommandBuilder WaspProjectContext ShellCommand
startWaspInBackgroundInOwnProcessGroup ports = do
  stopAppOnExit <- stopAppOnExitTrap ports
  devCommand <- waspCliDevWithPorts ports
  return $
    stopAppOnExit
      ~&& ("{ perl -e 'setpgrp(0, 0); exec @ARGV' " ++ devCommand ++ " > " ++ waspDevLogFile ++ " 2>&1 & }")
      ~&& "WASP_DEV_PID=$!"

waspCliDevWithPorts :: TestPorts -> ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDevWithPorts ports = do
  devCommand <- waspCliDev
  return $
    unwords
      [ devCommand,
        "--client-port",
        show ports.clientPort,
        "--server-port",
        show ports.serverPort,
        "--db-port",
        show ports.dbPort
      ]

-- | Registers an EXIT trap that stops whatever is left of the app when the
-- test case ends, even if it fails.
stopAppOnExitTrap :: TestPorts -> ShellCommandBuilder WaspProjectContext ShellCommand
stopAppOnExitTrap ports = do
  projectDir <- asks waspProjectDir
  let projectLockFile = fromAbsDir projectDir ++ ".wasp/.projectlock"
      stopApp =
        unwords
          [ "kill \"$WASP_DEV_PID\" 2>/dev/null;",
            "kill \"$(jq .pid " ++ projectLockFile ++ " 2>/dev/null)\" 2>/dev/null;",
            "lsof -ti tcp:" ++ show ports.clientPort ++ "," ++ show ports.serverPort ++ " -sTCP:LISTEN | xargs kill 2>/dev/null"
          ]
  return $ "trap '" ++ stopApp ++ "' EXIT"

-- | Outside the project dir, so that writing to it doesn't trigger Wasp's file
-- watcher.
waspDevLogFile :: FilePath
waspDevLogFile = "../wasp-dev.log"

waitUntilWaspExits :: String -> ShellCommand
waitUntilWaspExits = waitUntil 60 "! kill -0 \"$WASP_DEV_PID\" 2>/dev/null"

waitUntilAppIsListening :: TestPorts -> ShellCommand
waitUntilAppIsListening ports =
  waitUntil
    300
    (isPortListening ports.clientPort ~&& isPortListening ports.serverPort)
    "The app didn't start listening on its ports."

-- | Returns as soon as nothing listens on the app's ports anymore, and fails
-- if something still does after 30 seconds.
waitUntilAppStopsListening :: TestPorts -> ShellCommand
waitUntilAppStopsListening ports =
  waitUntil
    30
    (("! " ++ isPortListening ports.clientPort) ~&& ("! " ++ isPortListening ports.serverPort))
    "Something kept listening on the app's ports after Wasp stopped."

-- | Checks for a listening socket instead of making a request, so that it
-- can't hang on an app that accepts connections but doesn't respond.
isPortListening :: Int -> ShellCommand
isPortListening port = "lsof -ti tcp:" ++ show port ++ " -sTCP:LISTEN > /dev/null"
