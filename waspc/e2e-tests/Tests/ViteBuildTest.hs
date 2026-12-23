module Tests.ViteBuildTest (viteBuildTest) where

import Control.Monad.Reader (ask)
import Data.Text qualified as T
import NeatInterpolation (trimming)
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    TestContext,
    WaspProjectContext (..),
    appendToFile,
    assertCommandFails,
    assertCommandFailsWith,
    createTestWaspProject,
    executePackageBinary,
    inTestWaspProjectDir,
    installDependencies,
    setWaspDbToPSQL,
    useStrictInstallLayout,
    waspCliBuild,
    writeToFile,
  )
import StrongPath (relfile, (</>))
import StrongPath qualified as SP
import Test (Test (..), TestCase (..))
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Generator.WebAppGenerator (viteBuildDirPath)
import Wasp.Project.Env (dotEnvClient)

viteBuildTest :: Test
viteBuildTest =
  Test
    "vite-build"
    [ TestCase
        "fail-on-missing-required-env-vars"
        (createViteBuildTestCase [assertCommandFails viteBuild]),
      TestCase
        "success-with-required-env-vars"
        (createViteBuildTestCase [appendInlineEnvVars [apiUrlEnvVar] <$> viteBuild]),
      TestCase
        "fail-missing-inline-env-var"
        ( createViteBuildTestCase
            [ appendInlineEnvVars [apiUrlEnvVar] <$> viteBuild,
              assertCommandFails (assertBuildOutputContains inlineEnvVarValue)
            ]
        ),
      TestCase
        -- Based on https://github.com/wasp-lang/wasp/issues/3741
        "succeed-inline-env-var"
        ( createViteBuildTestCase
            [ appendInlineEnvVars [apiUrlEnvVar, (testEnvVarKey, inlineEnvVarValue)] <$> viteBuild,
              assertBuildOutputContains inlineEnvVarValue
            ]
        ),
      TestCase
        "ignore-dotenv-client-file-in-build"
        ( createViteBuildTestCase
            [ writeDotEnvClientFile dotEnvFileValue,
              appendInlineEnvVars [apiUrlEnvVar] <$> viteBuild,
              assertCommandFails (assertBuildOutputContains dotEnvFileValue)
            ]
        ),
      TestCase
        "inline-env-vars-work-with-env-file-present"
        ( createViteBuildTestCase
            [ writeDotEnvClientFile dotEnvFileValue,
              appendInlineEnvVars [apiUrlEnvVar, (testEnvVarKey, inlineEnvVarValue)] <$> viteBuild,
              assertBuildOutputContains inlineEnvVarValue
            ]
        ),
      TestCase
        "fail-on-user-code-type-error"
        ( createViteBuildTestCase
            [ addTypeErrorToSrcFile,
              assertCommandFails viteBuildWithApiUrl
            ]
        ),
      TestCase
        "fail-on-server-import-in-client-code"
        ( createViteBuildTestCase
            [ addServerImportToSrcFile,
              assertCommandFailsWith "Server code cannot be imported in the client code" viteBuildWithApiUrl
            ]
        ),
      TestCase
        "ignore-wasp-ts-type-errors"
        ( createViteBuildTestCase
            [ addTypeErrorToWaspTsFile,
              viteBuildWithApiUrl
            ]
        ),
      TestCase
        "fail-on-user-defined-client-port"
        ( createViteBuildTestCase
            [ writeViteConfigWithServerPort,
              assertCommandFails viteBuildWithApiUrl
            ]
        ),
      TestCase
        "succeed-with-strict-install-layout"
        ( createViteBuildTestCase
            [ useStrictInstallLayout,
              return "rm -rf node_modules .wasp",
              installDependencies,
              waspCliBuild,
              viteBuildWithApiUrl
            ]
        )
    ]
  where
    createViteBuildTestCase :: [ShellCommandBuilder WaspProjectContext ShellCommand] -> ShellCommandBuilder TestContext [ShellCommand]
    createViteBuildTestCase commands =
      sequence
        [ createTestWaspProject minimalStarterTemplate,
          inTestWaspProjectDir $ [setWaspDbToPSQL, writeMainPageTsx, waspCliBuild] ++ commands
        ]

    viteBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
    viteBuild = executePackageBinary "vite" ["build"]

    viteBuildWithApiUrl :: ShellCommandBuilder WaspProjectContext ShellCommand
    viteBuildWithApiUrl = appendInlineEnvVars [apiUrlEnvVar] <$> viteBuild

    assertBuildOutputContains :: String -> ShellCommandBuilder WaspProjectContext ShellCommand
    assertBuildOutputContains value = return $ "grep -r '" ++ value ++ "' " ++ SP.fromRelDir viteBuildDirPath

    writeMainPageTsx :: ShellCommandBuilder WaspProjectContext ShellCommand
    writeMainPageTsx = do
      waspProjectContext <- ask
      let testEnvVarKeyText = T.pack testEnvVarKey
      writeToFile
        (waspProjectContext.waspProjectDir </> [relfile|src/MainPage.tsx|])
        [trimming|
          export function MainPage() {
            return <h2>{import.meta.env.${testEnvVarKeyText}}</h2>
          }
        |]

    writeViteConfigWithServerPort :: ShellCommandBuilder WaspProjectContext ShellCommand
    writeViteConfigWithServerPort = do
      waspProjectContext <- ask
      writeToFile
        (waspProjectContext.waspProjectDir </> [relfile|vite.config.ts|])
        [trimming|
          import { wasp } from "@wasp/wasp/vite";
          import { defineConfig } from "vite";

          export default defineConfig({
            plugins: [wasp()],
            server: {
              port: 4000,
            },
          });
        |]

    writeDotEnvClientFile :: String -> ShellCommandBuilder WaspProjectContext ShellCommand
    writeDotEnvClientFile value = do
      waspProjectContext <- ask
      writeToFile (waspProjectContext.waspProjectDir </> dotEnvClient)
        $ T.pack
        $ testEnvVarKey ++ "=" ++ value

    addTypeErrorToSrcFile :: ShellCommandBuilder WaspProjectContext ShellCommand
    addTypeErrorToSrcFile = appendToFile "src/MainPage.tsx" typeError

    addServerImportToSrcFile :: ShellCommandBuilder WaspProjectContext ShellCommand
    addServerImportToSrcFile = appendToFile "src/MainPage.tsx" "import 'wasp/server'"

    addTypeErrorToWaspTsFile :: ShellCommandBuilder WaspProjectContext ShellCommand
    addTypeErrorToWaspTsFile = appendToFile "main.wasp.ts" typeError

    typeError :: T.Text
    typeError = "const shouldBeString: string = 123"

    appendInlineEnvVars :: [(String, String)] -> ShellCommand -> ShellCommand
    appendInlineEnvVars envVars command = foldr appendInlineEnvVar command envVars

    appendInlineEnvVar :: (String, String) -> ShellCommand -> ShellCommand
    appendInlineEnvVar (key, value) command = key ++ "=" ++ value ++ " " ++ command

    apiUrlEnvVar :: (String, String)
    apiUrlEnvVar = ("REACT_APP_API_URL", "http://localhost:3001")

    testEnvVarKey :: String
    testEnvVarKey = "REACT_APP_NAME"

    inlineEnvVarValue :: String
    inlineEnvVarValue = "RandomNameTest"

    dotEnvFileValue :: String
    dotEnvFileValue = "DotEnvFileValue"
