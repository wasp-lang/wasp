module Tests.WaspNpmPackageAvailableTest (waspNpmPackageAvailableTest) where

import Control.Monad.Reader (ask, asks)
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    WaspProjectContext (..),
    assertCommandFailsWith,
    createTestWaspProject,
    inTestWaspProjectDir,
    setWaspDbToPSQL,
    updatePackageJson,
    waspCliBuild,
    waspCliBuildStart,
    waspCliClean,
    waspCliCompile,
    waspCliCompletion,
    waspCliDbReset,
    waspCliDbStart,
    waspCliDeploy,
    waspCliDev,
    waspCliDockerfile,
    waspCliNews,
    waspCliShowBuild,
    waspCliShowSpec,
    waspCliStudio,
    waspCliTelemetry,
    waspCliVersion,
  )
import StrongPath (fromAbsDir, reldir, (</>))
import Test (Test (..), TestCase (..))
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Node.PackageManager (makeInstallCommand, showPackageManagerCommand)
import Wasp.Util.TextStyle (styleCode)
import Wasp.Version (waspVersion)

waspNpmPackageAvailableTest :: Test
waspNpmPackageAvailableTest =
  Test
    "wasp-npm-package-available"
    [ TestCase
        "commands-requiring-wasp-npm-package-fail-with-install-hint-when-missing"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $
                removeNodeModules
                  : map
                    assertCommandFailsWithInstallHint
                    [ waspCliCompile,
                      waspCliBuild,
                      waspCliShowSpec,
                      waspCliDockerfile,
                      waspCliStudio,
                      waspCliDbReset,
                      waspCliDeploy ["fly", "setup"],
                      waspCliDbStart,
                      waspCliDev
                    ]
            ]
        ),
      TestCase
        "compile-fails-with-stale-install-error-when-installed-wasp-npm-package-is-stale"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ setDeclaredWaspNpmPackageVersion (show waspVersion),
                  setInstalledWaspNpmPackageVersion nonexistentWaspVersion,
                  assertCommandFailsWith staleInstallError waspCliCompile
                ]
            ]
        ),
      TestCase
        "compile-fails-with-hint-when-wasp-npm-package-mismatches-directly-run-cli"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ setDeclaredWaspNpmPackageVersion nonexistentWaspVersion,
                  setInstalledWaspNpmPackageVersion nonexistentWaspVersion,
                  assertCommandFailsWith "but you ran the Wasp binary" waspCliCompile
                ]
            ]
        ),
      TestCase
        "compile-fails-with-hint-when-wasp-npm-package-mismatches-npm-cli"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ setDeclaredWaspNpmPackageVersion nonexistentWaspVersion,
                  setInstalledWaspNpmPackageVersion nonexistentWaspVersion,
                  assertCommandFailsWith "The installed Wasp is out of date" (runAsNpmCli waspCliCompile)
                ]
            ]
        ),
      TestCase
        "compile-fails-with-hint-when-wasp-npm-package-is-not-a-dependency"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ removeWaspNpmPackageDependency,
                  assertCommandFailsWith "Wasp is not a dependency of this project" waspCliCompile
                ]
            ]
        ),
      TestCase
        "compile-fails-when-wasp-npm-package-is-a-dev-dependency"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ moveWaspNpmPackageToDevDependencies,
                  assertCommandFailsWith "Wasp is a dev dependency of this project" waspCliCompile
                ]
            ]
        ),
      TestCase
        "build-start-fails-with-install-hint-when-wasp-npm-package-missing"
        -- `wasp build start` checks that `.wasp/out` holds a production build
        -- before it requires `@wasp/wasp`, so we build first and remove
        -- node_modules afterwards.
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ setWaspDbToPSQL,
                  waspCliBuild,
                  removeNodeModules,
                  assertCommandFailsWithInstallHint (waspCliBuildStart "")
                ]
            ]
        ),
      TestCase
        "commands-not-requiring-wasp-npm-package-succeed-when-missing"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir $
                removeNodeModules
                  -- Project-scoped commands that don't require @wasp/wasp to be installed.
                  : [ waspCliClean,
                      waspCliShowBuild,
                      -- Project-agnostic commands.
                      waspCliVersion,
                      waspCliCompletion,
                      waspCliTelemetry,
                      waspCliNews
                    ]
            ]
        )
    ]
  where
    removeNodeModules :: ShellCommandBuilder WaspProjectContext ShellCommand
    removeNodeModules = return "rm -rf node_modules"

    -- A project from before Wasp 0.27, which never declared @wasp/wasp.
    removeWaspNpmPackageDependency :: ShellCommandBuilder WaspProjectContext ShellCommand
    removeWaspNpmPackageDependency = return $ updatePackageJson [] "del(.dependencies[\"@wasp/wasp\"])"

    moveWaspNpmPackageToDevDependencies :: ShellCommandBuilder WaspProjectContext ShellCommand
    moveWaspNpmPackageToDevDependencies =
      return $
        updatePackageJson
          []
          ".devDependencies[\"@wasp/wasp\"] = .dependencies[\"@wasp/wasp\"] | del(.dependencies[\"@wasp/wasp\"])"

    nonexistentWaspVersion :: String
    nonexistentWaspVersion = "0.0.0-e2e-nonexistent"

    setDeclaredWaspNpmPackageVersion :: String -> ShellCommandBuilder WaspProjectContext ShellCommand
    setDeclaredWaspNpmPackageVersion version = return $ updatePackageJson [] $ ".dependencies[\"@wasp/wasp\"] = " ++ show version

    setInstalledWaspNpmPackageVersion :: String -> ShellCommandBuilder WaspProjectContext ShellCommand
    setInstalledWaspNpmPackageVersion version = do
      context <- ask
      let waspNpmPackageDir = context.waspProjectDir </> [reldir|node_modules/@wasp/wasp|]
      return $ "(cd " ++ fromAbsDir waspNpmPackageDir ++ " && " ++ updatePackageJson [] (".version = " ++ show version) ++ ")"

    -- Like the npm \@wasp/cli, which tells the binary its version.
    runAsNpmCli ::
      ShellCommandBuilder WaspProjectContext ShellCommand ->
      ShellCommandBuilder WaspProjectContext ShellCommand
    runAsNpmCli = fmap (("WASP_CLI_NPM_PACKAGE_VERSION=" ++ show waspVersion ++ " ") ++)

    assertCommandFailsWithInstallHint ::
      ShellCommandBuilder WaspProjectContext ShellCommand ->
      ShellCommandBuilder WaspProjectContext ShellCommand
    assertCommandFailsWithInstallHint commandBuilder = do
      packageManager <- asks (.packageManager)
      assertCommandFailsWith
        ("Run " ++ styleCode (showPackageManagerCommand $ makeInstallCommand packageManager))
        commandBuilder

    staleInstallError :: String
    staleInstallError = "The package.json asks for"
