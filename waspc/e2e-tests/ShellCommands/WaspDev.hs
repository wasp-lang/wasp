module ShellCommands.WaspDev
  ( TestPorts (..),
    makeTestPorts,
    runWaspDevAndStopIt,
    startWaspInBackground,
    startWaspInBackgroundInOwnProcessGroup,
    stopWaspWithSignal,
    waitUntilAppIsListening,
    waitUntilAppStopsListening,
    waitUntilWaspExits,
    waspDevLogFile,
  )
where

import Control.Monad.Reader (asks)
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    WaspProjectContext (..),
    waitUntil,
    waspCliDev,
    (~&&),
  )
import StrongPath (fromAbsDir)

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
