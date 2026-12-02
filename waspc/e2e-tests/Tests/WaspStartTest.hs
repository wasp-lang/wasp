module Tests.WaspStartTest (waspStartTest) where

import Control.Monad.Reader (asks)
import qualified Data.Text as T
import NeatInterpolation (trimming)
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    WaspProjectContext (..),
    createTestWaspProject,
    inTestWaspProjectDir,
    replaceMainWaspTsFile,
    waitUntil,
    waspCliCompile,
    waspCliStart,
    (~&&),
  )
import StrongPath (fromAbsDir)
import Test (Test (..), TestCase (..))
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Version (waspVersion)

-- | Each test case uses its own (client, server) ports, so they can run in
-- parallel.
waspStartTest :: Test
waspStartTest =
  Test
    "wasp-start"
    [ TestCase
        "fail-outside-project"
        (return [waspCliStartFails]),
      TestCase
        "succeed-uncompiled-project"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $
                runWaspStartAndStopIt "INT" (31000, 31001)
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
                  : runWaspStartAndStopIt "INT" (31010, 31011)
            ]
        ),
      TestCase
        "stop-on-sigterm"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $ runWaspStartAndStopIt "TERM" (31030, 31031)
            ]
        ),
      TestCase
        "stop-on-sighup"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $ runWaspStartAndStopIt "HUP" (31040, 31041)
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
                  return "kill -HUP \"-$WASP_START_PID\"",
                  return $ waitUntilWaspExits "Wasp didn't stop after SIGHUP.",
                  return $
                    waitUntil
                      30
                      "! ps -A -o pgid= | grep -qw \"$WASP_START_PID\""
                      "Some of the processes Wasp started kept running after SIGHUP."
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
                  return "! wait \"$WASP_START_PID\"",
                  return $ "grep -q 'Web app failed' " ++ waspStartLogFile,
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
        )
    ]
  where
    waspCliStartFails :: ShellCommand
    waspCliStartFails = "! $WASP_CLI_CMD start"

    assertDirectoryExists :: FilePath -> ShellCommand
    assertDirectoryExists dirFilePath = "[ -d '" ++ dirFilePath ++ "' ]"

    crashTestPorts :: (Int, Int)
    crashTestPorts = (31020, 31021)

    terminalHangupTestPorts :: (Int, Int)
    terminalHangupTestPorts = (31050, 31051)

    specChangeTestPorts :: (Int, Int)
    specChangeTestPorts = (31060, 31061)

    waitUntilRoutesModuleHas :: String -> ShellCommand
    waitUntilRoutesModuleHas routeName =
      waitUntil
        120
        ( "curl -s http://localhost:"
            ++ show (fst specChangeTestPorts)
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

    textWaspVersion :: T.Text
    textWaspVersion = T.pack . show $ waspVersion

    -- Kills the Vite dev server of this test case's project.
    crashWebApp :: ShellCommand
    crashWebApp = "pkill -KILL -f \"$PWD/node_modules/.bin/vite\""

-- | Runs `wasp start` in the background until the app is up, and then stops
-- it with the given signal (e.g. @INT@). Checks that Wasp stops the processes
-- it started, by checking that they stop listening on the app's ports
-- afterwards.
--
-- We send the signal only to Wasp, and not to its whole process group like
-- Ctrl+C in a terminal would, so that it's Wasp's job to stop the processes it
-- started.
runWaspStartAndStopIt :: String -> (Int, Int) -> [ShellCommandBuilder WaspProjectContext ShellCommand]
runWaspStartAndStopIt signal ports =
  [ startWaspInBackground ports,
    return $ waitUntilAppIsListening ports,
    return stopWaspWithSignal,
    return $ waitUntilAppStopsListening ports
  ]
  where
    -- `$WASP_START_PID` might not be Wasp's own PID (e.g. when `$WASP_CLI_CMD`
    -- is a wrapper script), so we read it from the project lock file instead.
    stopWaspWithSignal :: ShellCommand
    stopWaspWithSignal =
      ("kill -" ++ signal ++ " \"$(jq .pid .wasp/.projectlock)\"")
        ~&& waitUntilWaspExits ("Wasp didn't stop after SIG" ++ signal ++ ".")

-- | Stores the PID of the background process in `$WASP_START_PID`.
startWaspInBackground :: (Int, Int) -> ShellCommandBuilder WaspProjectContext ShellCommand
startWaspInBackground ports = do
  stopAppOnExit <- stopAppOnExitTrap ports
  startCommand <- waspCliStartWithPorts ports
  return $
    stopAppOnExit
      ~&& ("{ " ++ startCommand ++ " > " ++ waspStartLogFile ++ " 2>&1 & }")
      ~&& "WASP_START_PID=$!"

-- | Like 'startWaspInBackground', but in a new process group, like a terminal
-- would do. The process group's ID is the same as `$WASP_START_PID`.
startWaspInBackgroundInOwnProcessGroup :: (Int, Int) -> ShellCommandBuilder WaspProjectContext ShellCommand
startWaspInBackgroundInOwnProcessGroup ports = do
  stopAppOnExit <- stopAppOnExitTrap ports
  startCommand <- waspCliStartWithPorts ports
  return $
    stopAppOnExit
      ~&& ("{ perl -e 'setpgrp(0, 0); exec @ARGV' " ++ startCommand ++ " > " ++ waspStartLogFile ++ " 2>&1 & }")
      ~&& "WASP_START_PID=$!"

waspCliStartWithPorts :: (Int, Int) -> ShellCommandBuilder WaspProjectContext ShellCommand
waspCliStartWithPorts (clientPort, serverPort) = do
  startCommand <- waspCliStart
  return $
    unwords
      [ startCommand,
        "--client-port",
        show clientPort,
        "--server-port",
        show serverPort
      ]

-- | Registers an EXIT trap that stops whatever is left of the app when the
-- test case ends, even if it fails.
stopAppOnExitTrap :: (Int, Int) -> ShellCommandBuilder WaspProjectContext ShellCommand
stopAppOnExitTrap (clientPort, serverPort) = do
  projectDir <- asks waspProjectDir
  let projectLockFile = fromAbsDir projectDir ++ ".wasp/.projectlock"
      stopApp =
        unwords
          [ "kill \"$WASP_START_PID\" 2>/dev/null;",
            "kill \"$(jq .pid " ++ projectLockFile ++ " 2>/dev/null)\" 2>/dev/null;",
            "lsof -ti tcp:" ++ show clientPort ++ "," ++ show serverPort ++ " -sTCP:LISTEN | xargs kill 2>/dev/null"
          ]
  return $ "trap '" ++ stopApp ++ "' EXIT"

-- | Outside the project dir, so that writing to it doesn't trigger Wasp's file
-- watcher.
waspStartLogFile :: FilePath
waspStartLogFile = "../wasp-start.log"

waitUntilWaspExits :: String -> ShellCommand
waitUntilWaspExits = waitUntil 60 "! kill -0 \"$WASP_START_PID\" 2>/dev/null"

waitUntilAppIsListening :: (Int, Int) -> ShellCommand
waitUntilAppIsListening (clientPort, serverPort) =
  waitUntil
    300
    (isPortListening clientPort ~&& isPortListening serverPort)
    "The app didn't start listening on its ports."

-- | Returns as soon as nothing listens on the app's ports anymore, and fails
-- if something still does after 30 seconds.
waitUntilAppStopsListening :: (Int, Int) -> ShellCommand
waitUntilAppStopsListening (clientPort, serverPort) =
  waitUntil
    30
    (("! " ++ isPortListening clientPort) ~&& ("! " ++ isPortListening serverPort))
    "Something kept listening on the app's ports after Wasp stopped."

-- | Checks for a listening socket instead of making a request, so that it
-- can't hang on an app that accepts connections but doesn't respond.
isPortListening :: Int -> ShellCommand
isPortListening port = "lsof -ti tcp:" ++ show port ++ " -sTCP:LISTEN > /dev/null"
