module Tests.WaspProjectLockTest (waspProjectLockTest) where

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy.Char8 qualified as BLC
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    WaspProjectContext,
    createTestWaspProject,
    inTestWaspProjectDir,
    waspCliClean,
    waspCliCompile,
    waspCliDev,
    waspCliInstall,
    (~&&),
  )
import Test (Test (..), TestCase (..))
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Cli.DevStatus (ClientStatus (..), CompilationStatus (..), DatabaseStatus (..), DevStatus (..), ServerState (..), ServerStatus (..))
import Wasp.Cli.ProjectLock.Data (ProjectLockData (..))

waspProjectLockTest :: Test
waspProjectLockTest =
  Test
    "wasp-project-lock"
    [ TestCase
        "fail-while-another-wasp-command-holds-the-lock"
        -- To test the lock we need a Wasp command that holds it for as long as
        -- we want. We get that by running `wasp install` in the background and
        -- stalling the `npm install` it does, via an npm preinstall hook that
        -- waits for a signal file we create. In short:
        --   1. `wasp install` starts, acquires the lock, and gets stuck inside
        --      `npm install`, so it keeps holding the lock.
        --   2. Meanwhile, `wasp clean` must fail and name the holder's PID.
        --   3. We signal the hook to stop waiting, so `wasp install` finishes
        --      and drops the lock, and `wasp clean` works again.
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ return addBlockingNpmPreinstallHook,
                  startWaspInstallInBackground,
                  return waitForLockToBeHeld,
                  assertWaspCleanFailsMentioningLockHolder,
                  return releaseLockAndAwaitWaspInstall,
                  -- The lock died with its holder, so the next command just works.
                  waspCliClean
                ]
            ]
        ),
      TestCase
        "succeed-after-lock-holder-is-killed-while-its-child-keeps-running"
        -- The lock holder starts a child process (`npm install`, stalled by the
        -- preinstall hook). If the holder is killed with `kill -9`, it can't
        -- clean up, so the child keeps running as an orphan. The child must not
        -- have inherited the lock file descriptor, otherwise it would keep
        -- holding the lock and block other Wasp commands.
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ return addBlockingNpmPreinstallHook,
                  startWaspInstallInBackground,
                  return waitForLockToBeHeld,
                  return $ "WASP_E2E_ORPHAN_PID=$(pgrep -P " ++ lockOwnerPid ++ ")",
                  return $ "kill -9 " ++ lockOwnerPid,
                  return $ waitUntil "! kill -0 \"$WASP_E2E_LOCK_HOLDER_PID\"",
                  -- The lock died with its holder, even though the orphan is still running.
                  waspCliClean,
                  return "kill -0 \"$WASP_E2E_ORPHAN_PID\"",
                  -- We wait for the orphan to exit, so it doesn't outlive the test
                  -- or write to the test directory while it's being deleted.
                  return $ "touch " ++ releaseLockSignalFile,
                  return $ waitUntil "! kill -0 \"$WASP_E2E_ORPHAN_PID\""
                ]
            ]
        ),
      TestCase
        "succeed-with-leftover-lock-file"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ -- A lock file whose owner died: the file exists, but no
                  -- process holds the OS-level lock on it.
                  return $
                    "mkdir -p .wasp"
                      ~&& writeLockFile ProjectLockData {pid = 999999999, isDevSession = False},
                  waspCliClean
                ]
            ]
        ),
      TestCase
        "db-command-ignores-stale-dev-status-while-another-command-holds-the-lock"
        -- If `wasp dev` crashed, `dev-status.json` is left behind on disk, but
        -- `.projectlock` is released. When another command (`wasp install`)
        -- later holds `.projectlock` (with `isDevSession = False`), both
        -- `wasp show status` and `wasp db *` must ignore the stale `dev-status.json`.
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ waspCliCompile,
                  return $
                    writeDevStatusFile
                      DevStatus
                        { pid = 999999999,
                          compilation = CompilationUpToDate [],
                          client = ClientStatus Nothing,
                          server = ServerStatus {url = Nothing, state = Updating, upToDate = False},
                          database = DatabasePending
                        },
                  return addBlockingNpmPreinstallHook,
                  startWaspInstallInBackground,
                  return waitForLockToBeHeld,
                  return "! $WASP_CLI_CMD show status",
                  return $ assertWaspDbMigrateDevFailsWith "is working on this project right now.",
                  return $ "grep -qF " ++ waitingForCompilationMessage ++ " .wasp-e2e-db.log",
                  return releaseLockAndAwaitWaspInstall
                ]
            ]
        ),
      TestCase
        "db-command-runs-alongside-watcher-only-while-generated-app-is-up-to-date"
        -- We hold `.projectlock` (as a dev session) with a real `wasp dev`
        -- stalled inside its initial `npm install` (via the preinstall hook),
        -- and then rewrite `dev-status.json` to step through the compilation
        -- statuses without starting Vite or the server.
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ -- The db command won't compile the project while the lock
                  -- is held, so the generated app must already be there.
                  waspCliCompile,
                  return forceNextNpmInstall,
                  return addBlockingNpmPreinstallHook,
                  startStalledWaspDevInBackground,
                  return waitForLockToBeHeld,
                  -- `wasp dev` starts with `compilation = Compiling`, so the
                  -- db command waits for it and proceeds without compiling once
                  -- compilation is up to date.
                  return startWaspDbMigrateDevInBackground,
                  return $ waitUntil $ "grep -qF " ++ waitingForCompilationMessage ++ " .wasp-e2e-db.log",
                  return $ setDevStatusCompilation (CompilationUpToDate []),
                  return "wait \"$WASP_E2E_DB_PID\"",
                  return "grep -qF 'is already watching this project, skipping compilation.' .wasp-e2e-db.log",
                  return $ setDevStatusCompilation (CompilationFailed [] []),
                  return $ assertWaspDbMigrateDevFailsWith "is running for this project, but it failed to compile it.",
                  return stopStalledWaspDev
                ]
            ]
        )
    ]
  where
    -- The lock holder is a real Wasp process (`wasp install` or `wasp dev`)
    -- that acquires its lock and then runs `npm install` in the project
    -- dir, which this hook stalls until signaled (or ~120s pass). The hook
    -- also tells us, via the marker file, when the command is far enough along
    -- to be holding the lock.
    addBlockingNpmPreinstallHook :: ShellCommand
    addBlockingNpmPreinstallHook =
      "npm pkg set 'scripts.preinstall=" ++ preinstallHookScript ++ "'"

    preinstallHookScript :: String
    preinstallHookScript =
      "touch "
        ++ lockAcquiredMarkerFile
        ++ " && i=0 && until [ -f "
        ++ releaseLockSignalFile
        ++ " ]; do i=$((i+1)); [ \"$i\" -lt 600 ] || exit 1; sleep 0.2; done"

    startWaspInstallInBackground :: ShellCommandBuilder WaspProjectContext ShellCommand
    startWaspInstallInBackground = do
      installCommand <- waspCliInstall
      return $
        ("{ " ++ installCommand ++ " > .wasp-e2e-install.log 2>&1 & }")
          ~&& "WASP_E2E_LOCK_HOLDER_PID=$!"

    -- Remove the installed-deps log left by `waspCliCompile` so `wasp dev`
    -- runs `npm install` and hits the preinstall hook instead of skipping it.
    forceNextNpmInstall :: ShellCommand
    forceNextNpmInstall = "rm -f .wasp/out/installedNpmDepsLog.json"

    startStalledWaspDevInBackground :: ShellCommandBuilder WaspProjectContext ShellCommand
    startStalledWaspDevInBackground = do
      devCommand <- waspCliDev
      return $
        ( "trap 'kill -INT \"$(jq .pid .wasp/.projectlock 2>/dev/null)\" 2>/dev/null; kill \"$WASP_E2E_LOCK_HOLDER_PID\" 2>/dev/null; touch "
            ++ releaseLockSignalFile
            ++ "' EXIT"
        )
          ~&& ("{ " ++ devCommand ++ " > .wasp-e2e-dev.log 2>&1 & }")
          ~&& "WASP_E2E_LOCK_HOLDER_PID=$!"

    waitForLockToBeHeld :: ShellCommand
    waitForLockToBeHeld = waitUntil $ "[ -f " ++ lockAcquiredMarkerFile ++ " ]"

    -- Polls the given condition for up to ~120s.
    waitUntil :: ShellCommand -> ShellCommand
    waitUntil condition =
      "( i=0; until " ++ condition ++ "; do i=$((i+1)); [ \"$i\" -lt 600 ] || exit 1; sleep 0.2; done )"

    -- The reported PID must be exactly the one the holding process wrote into
    -- the lock file.
    assertWaspCleanFailsMentioningLockHolder :: ShellCommandBuilder WaspProjectContext ShellCommand
    assertWaspCleanFailsMentioningLockHolder = do
      cleanCommand <- waspCliClean
      return $
        ("! " ++ cleanCommand ++ " > .wasp-e2e-clean.log 2>&1")
          ~&& assertLogMentionsLockHolder ".wasp-e2e-clean.log" "is already running for this project."

    assertWaspDbMigrateDevFailsWith :: String -> ShellCommand
    assertWaspDbMigrateDevFailsWith messageAfterLockHolder =
      ("! " ++ waspCliDbMigrateDev ++ " > .wasp-e2e-db.log 2>&1")
        ~&& assertLogMentionsLockHolder ".wasp-e2e-db.log" messageAfterLockHolder

    assertLogMentionsLockHolder :: FilePath -> String -> ShellCommand
    assertLogMentionsLockHolder logFile messageAfterLockHolder =
      "grep -qF \"A Wasp command (PID " ++ lockOwnerPid ++ ") " ++ messageAfterLockHolder ++ "\" " ++ logFile

    -- Shell expression for the PID that the lock holder wrote into the lock file.
    lockOwnerPid :: String
    lockOwnerPid = "$(jq .pid .wasp/.projectlock)"

    writeLockFile :: ProjectLockData -> ShellCommand
    writeLockFile projectLockData =
      "printf %s '" ++ BLC.unpack (Aeson.encode projectLockData) ++ "' > .wasp/.projectlock"

    writeDevStatusFile :: DevStatus -> ShellCommand
    writeDevStatusFile devStatus =
      "printf %s '" ++ BLC.unpack (Aeson.encode devStatus) ++ "' > .wasp/dev-status.json"

    setDevStatusCompilation :: CompilationStatus -> ShellCommand
    setDevStatusCompilation compilationStatus =
      ( "WASP_E2E_DEV_STATUS_CONTENTS=$(jq -c --argjson compilation '"
          ++ BLC.unpack (Aeson.encode compilationStatus)
          ++ "' '.compilation = $compilation' .wasp/dev-status.json)"
      )
        ~&& "printf %s \"$WASP_E2E_DEV_STATUS_CONTENTS\" > .wasp/dev-status.json.tmp"
        ~&& "mv .wasp/dev-status.json.tmp .wasp/dev-status.json"

    startWaspDbMigrateDevInBackground :: ShellCommand
    startWaspDbMigrateDevInBackground =
      ("{ " ++ waspCliDbMigrateDev ++ " > .wasp-e2e-db.log 2>&1 & }")
        ~&& "WASP_E2E_DB_PID=$!"

    waspCliDbMigrateDev :: ShellCommand
    waspCliDbMigrateDev = "$WASP_CLI_CMD db migrate-dev --name foo"

    waitingForCompilationMessage :: String
    waitingForCompilationMessage = "'Waiting for compilation to finish'"

    releaseLockAndAwaitWaspInstall :: ShellCommand
    releaseLockAndAwaitWaspInstall =
      "touch " ++ releaseLockSignalFile ++ " && wait \"$WASP_E2E_LOCK_HOLDER_PID\""

    stopStalledWaspDev :: ShellCommand
    stopStalledWaspDev =
      "kill -INT \""
        ++ lockOwnerPid
        ++ "\""
          ~&& waitUntil "! kill -0 \"$WASP_E2E_LOCK_HOLDER_PID\" 2>/dev/null"
          ~&& ("touch " ++ releaseLockSignalFile)

    lockAcquiredMarkerFile :: FilePath
    lockAcquiredMarkerFile = ".wasp-e2e-lock-acquired"

    -- Created by the test to tell the preinstall hook to stop waiting, which
    -- lets `wasp install` (and with it the lock) finish.
    releaseLockSignalFile :: FilePath
    releaseLockSignalFile = ".wasp-e2e-release-lock"
