module Tests.WaspDbSeedTest (waspDbSeedTest) where

import Control.Monad.Reader (ask)
import qualified Data.Text as T
import NeatInterpolation (trimming)
import ShellCommands (ShellCommand, ShellCommandBuilder, WaspProjectContext (..), appendToFile, appendToPrismaFile, assertCommandFailsWith, createSeedFile, createTestWaspProject, inTestWaspProjectDir, replaceMainWaspTsFile, waspCliCompile, waspCliDbMigrateDev, waspCliDbSeed, waspCliDbSeedWithoutName, waspCliDbSeedWithoutNameFailsNonInteractively, writeToFile, (~&&))
import StrongPath (relfile, (</>))
import Test (Test (..), TestCase (..))
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Version (waspVersion)

waspDbSeedTest :: Test
waspDbSeedTest =
  Test
    "wasp-db-seed"
    [ TestCase
        "fail-outside-project"
        (return [waspCliDbSeedFails]),
      -- FIXME: find a way without seed commands
      -- Both in 'WaspDbResetTest.hs' and in `WaspDbSeedTest.hs`
      -- I have the following comments with `FIXME`.
      -- This is because I needed access database to either do some action or assert state.
      -- I didn't want to bring in any extra dependencies.
      -- I wanted it to be database agnostic.
      -- The only way I found to do it through Wasp was by using the seeding scripts.
      -- They can only return the exit code, but that is enough.
      -- An alternative would be to directly use the `npx prisma execute` from the server files,
      -- but I thought that typescript was more understandable than SQL (and more db agnostic).
      TestCase
        "succeed-seed-name-given-multiple-seeds"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $
                setUpProjectWithMultipleSeeds
                  ++ [ waspCliDbSeed $ T.unpack seedScriptThatAssertsTasksTableIsEmptyName,
                       waspCliDbSeed $ T.unpack seedScriptThatPopulatesTasksTableName,
                       waspCliDbSeed $ T.unpack seedScriptThatAssertsTasksTableIsNotEmptyName
                     ]
            ]
        ),
      TestCase
        "succeed-no-seed-name-single-seed"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $ setUpProjectWithSingleSeed ++ [waspCliDbSeedWithoutName]
            ]
        ),
      TestCase
        "fail-no-seed-name-multiple-seeds-non-interactive"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $ setUpProjectWithMultipleSeeds ++ [waspCliDbSeedWithoutNameFailsNonInteractively]
            ]
        ),
      TestCase
        "succeed-seed-from-project-dir-with-server-env"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ appendToPrismaFile taskPrismaModel,
                  appendToFile ".env.server" "SEED_TEST_VAR=fromEnvServer",
                  createSeedFile
                    (T.unpack seedScriptThatAssertsServerEnvName <> ".ts")
                    seedScriptThatAssertsServerEnv,
                  replaceMainWaspTsFile mainWaspTsWithServerEnvSeed,
                  waspCliCompile,
                  waspCliDbMigrateDev "foo",
                  return replaceRootDotenvWithDecoy,
                  waspCliDbSeed $ T.unpack seedScriptThatAssertsServerEnvName
                ]
            ]
        ),
      -- The seed's `tsc --build` doesn't notice changes in the SDK, so after a
      -- successful seed it would treat the user's code as up to date.
      TestCase
        "fail-when-spec-change-breaks-user-code-types"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ waspCliCompile,
                  appendToPrismaFile taskPrismaModel,
                  waspCliDbMigrateDev "foo",
                  createSeedFile
                    (T.unpack seedScriptThatDoesNothingName <> ".ts")
                    seedScriptThatDoesNothing,
                  writeGetTasksQueryFile,
                  replaceMainWaspTsFile $ mainWaspTsWithGetTasksQuery "[\"Task\"]",
                  waspCliDbSeed $ T.unpack seedScriptThatDoesNothingName,
                  -- Without access to `Task`, `getTasks` no longer type checks.
                  replaceMainWaspTsFile $ mainWaspTsWithGetTasksQuery "[]",
                  assertCommandFailsWith "Property 'Task' does not exist" $
                    waspCliDbSeed (T.unpack seedScriptThatDoesNothingName)
                ]
            ]
        )
    ]
  where
    waspCliDbSeedFails :: ShellCommand
    waspCliDbSeedFails = "! $WASP_CLI_CMD db seed"

    setUpProjectWithMultipleSeeds :: [ShellCommandBuilder WaspProjectContext ShellCommand]
    setUpProjectWithMultipleSeeds =
      [ waspCliCompile,
        appendToPrismaFile taskPrismaModel,
        waspCliDbMigrateDev "foo",
        createSeedFile
          (T.unpack seedScriptThatPopulatesTasksTableName <> ".ts")
          seedScriptThatPopulatesTasksTable,
        createSeedFile
          (T.unpack seedScriptThatAssertsTasksTableIsEmptyName <> ".ts")
          seedScriptThatAssertsTasksTableIsEmpty,
        createSeedFile
          (T.unpack seedScriptThatAssertsTasksTableIsNotEmptyName <> ".ts")
          seedScriptThatAssertsTasksTableIsNotEmpty,
        replaceMainWaspTsFile mainWaspTsWithMultipleSeeds
      ]

    setUpProjectWithSingleSeed :: [ShellCommandBuilder WaspProjectContext ShellCommand]
    setUpProjectWithSingleSeed =
      [ waspCliCompile,
        appendToPrismaFile taskPrismaModel,
        waspCliDbMigrateDev "foo",
        createSeedFile
          (T.unpack seedScriptThatPopulatesTasksTableName <> ".ts")
          seedScriptThatPopulatesTasksTable,
        replaceMainWaspTsFile mainWaspTsWithSingleSeed
      ]

    taskPrismaModel :: T.Text
    taskPrismaModel =
      [trimming|
        model Task {
          id          Int     @id @default(autoincrement())
          description String
          isDone      Boolean @default(false)
        }
      |]

    mainWaspTsWithSingleSeed :: T.Text
    mainWaspTsWithSingleSeed =
      [trimming|
        import { app, page, route } from "@wasp/spec";
        import { MainPage } from "./src/MainPage" with { type: "ref" };
        import { $seedScriptThatPopulatesTasksTableName } from "./src/db/$seedScriptThatPopulatesTasksTableName" with { type: "ref" };

        export default app({
          name: "waspDbSeedTest",
          title: "waspDbSeedTest",
          wasp: { version: "$textWaspVersion" },
          head: ["<link rel='icon' href='/favicon.ico' />"],
          db: {
            seeds: [$seedScriptThatPopulatesTasksTableName]
          },
          spec: [
            route("RootRoute", "/", page(MainPage)),
          ]
        })
      |]

    mainWaspTsWithMultipleSeeds :: T.Text
    mainWaspTsWithMultipleSeeds =
      [trimming|
        import { app, page, route } from "@wasp/spec";
        import { MainPage } from "./src/MainPage" with { type: "ref" };
        import { $seedScriptThatPopulatesTasksTableName } from "./src/db/$seedScriptThatPopulatesTasksTableName" with { type: "ref" };
        import { $seedScriptThatAssertsTasksTableIsEmptyName } from "./src/db/$seedScriptThatAssertsTasksTableIsEmptyName" with { type: "ref" };
        import { $seedScriptThatAssertsTasksTableIsNotEmptyName } from "./src/db/$seedScriptThatAssertsTasksTableIsNotEmptyName" with { type: "ref" };

        export default app({
          name: "waspDbSeedTest",
          title: "waspDbSeedTest",
          wasp: { version: "$textWaspVersion" },
          head: ["<link rel='icon' href='/favicon.ico' />"],
          db: {
            seeds: [
              $seedScriptThatPopulatesTasksTableName,
              $seedScriptThatAssertsTasksTableIsEmptyName,
              $seedScriptThatAssertsTasksTableIsNotEmptyName
            ]
          },
          spec: [
            route("RootRoute", "/", page(MainPage)),
          ]
        })
      |]

    seedScriptThatPopulatesTasksTableName :: T.Text
    seedScriptThatPopulatesTasksTableName = "populateTasks"
    seedScriptThatPopulatesTasksTable =
      [trimming|
        import { prisma } from 'wasp/server'

        export async function $seedScriptThatPopulatesTasksTableName() {
          await prisma.task.create({
            data: { description: 'Test task', isDone: false }
          })
        }
      |]

    seedScriptThatAssertsTasksTableIsEmptyName :: T.Text
    seedScriptThatAssertsTasksTableIsEmptyName = "assertTasksEmpty"
    seedScriptThatAssertsTasksTableIsEmpty =
      [trimming|
        import { prisma } from 'wasp/server'

        export async function $seedScriptThatAssertsTasksTableIsEmptyName() {
          const taskCount = await prisma.task.count()
          if (taskCount !== 0) {
            throw new Error(`Expected tasks table to be empty, but found $${taskCount} tasks`)
          }
        }
      |]

    seedScriptThatAssertsTasksTableIsNotEmptyName :: T.Text
    seedScriptThatAssertsTasksTableIsNotEmptyName = "assertTasksNotEmpty"
    seedScriptThatAssertsTasksTableIsNotEmpty =
      [trimming|
        import { prisma } from 'wasp/server'

        export async function $seedScriptThatAssertsTasksTableIsNotEmptyName() {
          const taskCount = await prisma.task.count()
          if (taskCount === 0) {
            throw new Error('Expected tasks table to have data, but it was empty')
          }
        }
      |]

    -- npm usually hoists `dotenv` to the project root's `node_modules`. We move it
    -- into the server's `node_modules` and leave a decoy in its place, so the seed
    -- only passes if the server loads `dotenv` from the server package. The decoy
    -- still provides `parse`, which the Prisma CLI uses to check the db connection.
    replaceRootDotenvWithDecoy :: ShellCommand
    replaceRootDotenvWithDecoy =
      "mkdir -p .wasp/out/server/node_modules"
        ~&& "rm -rf .wasp/out/server/node_modules/dotenv"
        ~&& "mv node_modules/dotenv .wasp/out/server/node_modules/dotenv"
        ~&& "mkdir node_modules/dotenv"
        ~&& "echo '{\"name\": \"dotenv\"}' > node_modules/dotenv/package.json"
        ~&& "echo 'exports.parse = require(\"../../.wasp/out/server/node_modules/dotenv\").parse;' > node_modules/dotenv/index.js"
        ~&& "echo 'exports.config = () => { throw new Error(\"Loaded the decoy dotenv\"); };' >> node_modules/dotenv/index.js"
        ~&& "echo 'throw new Error(\"Loaded the decoy dotenv\");' > node_modules/dotenv/config.js"

    mainWaspTsWithServerEnvSeed :: T.Text
    mainWaspTsWithServerEnvSeed =
      [trimming|
        import { app, page, route } from "@wasp/spec";
        import { MainPage } from "./src/MainPage" with { type: "ref" };
        import { $seedScriptThatAssertsServerEnvName } from "./src/db/$seedScriptThatAssertsServerEnvName" with { type: "ref" };

        export default app({
          name: "waspDbSeedTest",
          title: "waspDbSeedTest",
          wasp: { version: "$textWaspVersion" },
          head: ["<link rel='icon' href='/favicon.ico' />"],
          db: {
            seeds: [$seedScriptThatAssertsServerEnvName]
          },
          spec: [
            route("RootRoute", "/", page(MainPage)),
          ]
        })
      |]

    writeGetTasksQueryFile :: ShellCommandBuilder WaspProjectContext ShellCommand
    writeGetTasksQueryFile = do
      context <- ask
      writeToFile
        (context.waspProjectDir </> [relfile|src/getTasks.ts|])
        [trimming|
          import type { GetTasks } from "wasp/server/operations";

          export const getTasks: GetTasks = (_args, context) => context.entities.Task.findMany();
        |]

    mainWaspTsWithGetTasksQuery :: T.Text -> T.Text
    mainWaspTsWithGetTasksQuery getTasksEntities =
      [trimming|
        import { app, page, query, route } from "@wasp/spec";
        import { MainPage } from "./src/MainPage" with { type: "ref" };
        import { getTasks } from "./src/getTasks" with { type: "ref" };
        import { $seedScriptThatDoesNothingName } from "./src/db/$seedScriptThatDoesNothingName" with { type: "ref" };

        export default app({
          name: "waspDbSeedTest",
          title: "waspDbSeedTest",
          wasp: { version: "$textWaspVersion" },
          head: ["<link rel='icon' href='/favicon.ico' />"],
          db: {
            seeds: [$seedScriptThatDoesNothingName]
          },
          spec: [
            route("RootRoute", "/", page(MainPage)),
            query(getTasks, { entities: $getTasksEntities }),
          ]
        })
      |]

    seedScriptThatDoesNothingName :: T.Text
    seedScriptThatDoesNothingName = "doNothing"
    seedScriptThatDoesNothing =
      [trimming|
        export async function $seedScriptThatDoesNothingName() {}
      |]

    seedScriptThatAssertsServerEnvName :: T.Text
    seedScriptThatAssertsServerEnvName = "assertServerEnv"
    seedScriptThatAssertsServerEnv =
      [trimming|
        import fs from 'node:fs'

        export async function $seedScriptThatAssertsServerEnvName() {
          if (!fs.existsSync('main.wasp.ts')) {
            throw new Error(`Expected to run from the Wasp project dir, but ran from $${process.cwd()}`)
          }
          if (process.env.SEED_TEST_VAR !== 'fromEnvServer') {
            throw new Error(`Expected SEED_TEST_VAR from .env.server, but got $${process.env.SEED_TEST_VAR}`)
          }
        }
      |]

    textWaspVersion :: T.Text
    textWaspVersion = T.pack . show $ waspVersion
