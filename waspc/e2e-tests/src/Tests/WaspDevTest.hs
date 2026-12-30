module Tests.WaspDevTest (test_waspDev) where

import Control.Monad (void)
import Data.Text qualified as T
import E2E
import NeatInterpolation (trimming)
import StrongPath qualified as SP
import Tests.Fixtures (addMainWaspTsImports, addMainWaspTsSpecDeclaration, taskPrismaModel)
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Project.Common (generatedAppDirInWaspProjectDir)

test_waspDev :: TestTree
test_waspDev =
  testGroup
    "wasp-dev"
    [ test "fail-outside-project" $ waspFailsOutsideProject ["dev"],
      test "succeed-uncompiled-project" $
        withNewWaspProject minimalStarterTemplate $ do
          runWaspDevAndStopIt SIGINT
          -- `wasp dev` compiled the project and installed its dependencies.
          assertDirectoryExists $ SP.fromRelDir generatedAppDirInWaspProjectDir
          assertDirectoryExists nodeModulesDir,
      test "succeed-compiled-project" $
        withNewWaspProject minimalStarterTemplate $ do
          wasp ["compile"]
          runWaspDevAndStopIt SIGINT,
      test "stop-on-sigterm"
        $ withNewWaspProject minimalStarterTemplate
        $ runWaspDevAndStopIt SIGTERM,
      test "stop-on-sighup"
        $ withNewWaspProject minimalStarterTemplate
        $ runWaspDevAndStopIt SIGHUP,
      -- Closing the terminal sends SIGHUP to all the processes in it, not
      -- just to Wasp, so each of them reacts to it on its own.
      test "stop-on-terminal-hangup" $
        withNewWaspProject minimalStarterTemplate $ do
          -- Like a terminal, 'startInBackground' starts Wasp in its own process group.
          (app, _) <- startWaspInBackground
          signalProcessGroupOf SIGHUP app
          waitUntilExited app
          waitUntil "all processes Wasp started stop" settleTimeoutSeconds $
            not <$> processGroupOfExists app,
      dockerTest "start-and-stop-postgresql-dev-db" $
        withNewWaspProject minimalStarterTemplate $ do
          setDbToPostgres
          devDbDockerNames <- getDevDbDockerNames
          registerCleanupStep $ removeDevDbContainerAndVolume devDbDockerNames
          app <- runWaspDevAndStopIt SIGINT
          getOutput app >>= (`shouldSatisfy` T.isInfixOf devDbStartingMessage)
          waitUntilDevDbContainerIsGone devDbDockerNames
          -- Fails if we derived the names wrong, or if a container still uses it.
          docker ["volume", "rm", devDbDockerNames.volumeName],
      test "fail-when-web-app-crashes" $
        withNewWaspProject minimalStarterTemplate $ do
          (app, ports) <- startWaspInBackground
          crashWebApp
          result <- assertExitsWithFailure app stopTimeoutSeconds
          waitUntilNotListening (appPortList ports)
          assertOutputContains "Web app failed" result,
      test "serve-updated-routes-after-spec-change" $
        withNewWaspProject minimalStarterTemplate $ do
          (_, ports) <- startWaspInBackground
          -- Vite has to load the module before the change, so that we check
          -- that it doesn't keep serving the cached one.
          waitUntilRoutesModuleHas "RootRoute" ports
          addMainWaspTsSpecDeclaration "route(\"SecondRoute\", \"/second\", page(MainPage))"
          waitUntilRoutesModuleHas "SecondRoute" ports,
      dockerTest "connect-server-to-moved-dev-db" $
        withNewWaspProject minimalStarterTemplate $ do
          setDbToPostgres
          -- Wasp only gives the server a Prisma client if there are models.
          appendToFile prismaSchemaFile taskPrismaModel
          addDbCheckApi
          devDbDockerNames <- getDevDbDockerNames
          registerCleanupStep $ removeDevDbContainerAndVolume devDbDockerNames

          (app, ports) <-
            step "the server uses the database that `wasp db start` already runs" $ do
              dbPort <- allocatePort
              startDevDbOnPort dbPort
              (app, ports) <- startWaspInBackgroundWithDbPort dbPort
              -- Otherwise the server could pass the checks by using Wasp's own
              -- database instead of the one we move.
              getOutput app >>= (`shouldNotSatisfy` T.isInfixOf devDbStartingMessage)
              waitUntilServerQueriesDb ports
              return (app, ports)
          step "the server finds the database after it moves to another port" $ do
            stopDevDb devDbDockerNames
            allocatePort >>= startDevDbOnPort
            -- Saving a file that doesn't affect the server recompiles the app,
            -- which finds the database on its new port, so Wasp restarts the
            -- server with the new database URL.
            writeToFile "README.md" ""
            waitUntilServerQueriesDb ports

          getWaspPidFromLockFile >>= signalPid SIGINT
          waitUntilStopped app (appPortList ports)
    ]
  where
    -- Kills the Vite dev server of the test's project. `pkill` fails when it
    -- finds no such process.
    crashWebApp :: TestM ()
    crashWebApp = do
      viteBin <- resolvePath "node_modules/.bin/vite"
      void . run $ program "pkill" ["-KILL", "-f", viteBin]

    waitUntilRoutesModuleHas :: T.Text -> AppPorts -> TestM ()
    waitUntilRoutesModuleHas routeName ports =
      waitUntil ("the dev server serves " ++ T.unpack routeName ++ " in the routes module") recompileTimeoutSeconds $ do
        result <- request ports.clientPort "/@wasp/routes.tsx"
        return $ routeName `T.isInfixOf` result.stdout

    waitUntilServerQueriesDb :: AppPorts -> TestM ()
    waitUntilServerQueriesDb ports =
      waitUntil "the server can query the dev database" recompileTimeoutSeconds $ do
        result <- request ports.serverPort dbCheckPath
        return $ result.exitCode == ExitSuccess

    -- `--fail` makes curl fail on error responses too, not only when it can't
    -- connect.
    request :: Int -> String -> TestM ProcessResult
    request port path =
      runAllowingFailure
        (program "curl" ["--silent", "--fail", "http://localhost:" ++ show port ++ path])
          { timeoutSeconds = recompileTimeoutSeconds
          }

    -- Until the running app reflects a change in the project.
    recompileTimeoutSeconds :: Int
    recompileTimeoutSeconds = 2 * 60

    startDevDbOnPort :: Int -> TestM ()
    startDevDbOnPort port = void $ startDevDb ["--db-port", show port]

    -- Stopping the container also stops the `wasp db start` that runs it.
    stopDevDb :: DevDbDockerNames -> TestM ()
    stopDevDb devDbDockerNames = do
      docker ["stop", devDbDockerNames.containerName]
      waitUntilDevDbContainerIsGone devDbDockerNames

    -- An API that only succeeds when the server can query the database.
    addDbCheckApi :: TestM ()
    addDbCheckApi = do
      addMainWaspTsImports
        [ "import { api } from \"@wasp/spec\";",
          "import { dbCheck } from \"./src/dbCheck\" with { type: \"ref\" };"
        ]
      addMainWaspTsSpecDeclaration $ "api(\"GET\", \"" <> T.pack dbCheckPath <> "\", dbCheck)"
      writeToFile
        "src/dbCheck.ts"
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

    dbCheckPath :: String
    dbCheckPath = "/db-check"

-- | Runs `wasp dev` until the app is up, and then stops it with the signal.
-- Checks that Wasp stops the processes it started, by checking that nothing
-- listens on the app's ports afterwards.
--
-- We send the signal only to Wasp, and not to its whole process group like
-- Ctrl+C in a terminal would, so that it's Wasp's job to stop the processes it
-- started.
runWaspDevAndStopIt :: Signal -> TestM RunningProcess
runWaspDevAndStopIt sig = do
  (app, ports) <- startWaspInBackground
  getWaspPidFromLockFile >>= signalPid sig
  waitUntilStopped app (appPortList ports)
  return app

-- | Returns once the app listens on its ports.
startWaspInBackground :: TestM (RunningProcess, AppPorts)
startWaspInBackground = allocatePort >>= startWaspInBackgroundWithDbPort

-- | Wasp only uses the database port when it starts the dev database itself.
startWaspInBackgroundWithDbPort :: Int -> TestM (RunningProcess, AppPorts)
startWaspInBackgroundWithDbPort dbPort = do
  ports <- allocateAppPorts
  app <-
    startInBackground $
      waspCli ["dev", "--client-port", show ports.clientPort, "--server-port", show ports.serverPort, "--db-port", show dbPort]
  waitUntilListening app (appPortList ports) appStartTimeoutSeconds
  return (app, ports)
