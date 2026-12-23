module Tests.WaspNewTest (waspNewTest) where

import Control.Monad.Reader (asks)
import Data.List (intercalate)
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    TestContext (..),
    WaspProjectContext (..),
    assertCommandFailsWith,
    assertCommandOutputContainsAll,
    createTestWaspProject,
    inTestWaspProjectDir,
    runWaspScriptCommandText,
    waspCliCompile,
    waspCliNewWithPackageManagerName,
    waspCliNewWithPipedAnswersFails,
  )
import StrongPath (Dir, File, Path', Rel, (</>))
import StrongPath qualified as SP
import Test (Test (..), TestCase (..))
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (basicStarterTemplate, minimalStarterTemplate)
import Wasp.Generator.DbGenerator.Common (dbRootDirInGeneratedAppDir)
import Wasp.Node.PackageManager (PackageManager (..), supportedPackageManagers)
import Wasp.Node.PackageManager.PackageManager (ProjectRootDir)
import Wasp.Project.Common (WaspProjectDir, generatedAppDirInWaspProjectDir)
import Wasp.Project.Db.Dev.Sqlite (devDbFileInDbRootDir)
import Wasp.Project.Db.Migrations (dbMigrationsDirInWaspProjectDir)

waspNewTest :: Test
waspNewTest =
  Test
    "wasp-new"
    [ TestCase
        "create-minimal"
        ( sequence
            [ createTestWaspProject minimalStarterTemplate,
              inTestWaspProjectDir
                [ assertDirectoryDoesNotExist dbMigrationsDirInWaspProjectDir,
                  assertProjectIsSetUpForItsPackageManager,
                  waspCliCompile
                ]
            ]
        ),
      TestCase
        "create-with-unsupported-package-manager-fails"
        ( sequence
            [ assertCommandFailsWith "Wasp doesn't work with the package manager 'yarn'" $
                waspCliNewWithPackageManagerName "yarn" "wasp-app" minimalStarterTemplate
            ]
        ),
      TestCase
        "create-minimal-with-piped-answers-fails"
        (sequence [waspCliNewWithPipedAnswersFails "wasp-app" minimalStarterTemplate]),
      TestCase
        "create-basic"
        ( sequence
            [ createTestWaspProject basicStarterTemplate,
              inTestWaspProjectDir
                [ assertDirectoryExists dbMigrationsDirInWaspProjectDir,
                  assertFileExists devDbFileInWaspProjectDir
                ]
            ]
        ),
      TestCase
        "create-basic-leaves-database-from-environment-alone"
        ( sequence
            [ do
                packageManager <- asks (.waspProjectContext.packageManager)
                assertCommandOutputContainsAll
                  (("DATABASE_URL=file:./unrelated.db " ++) <$> createTestWaspProject basicStarterTemplate)
                  ["Migration skipped", runWaspScriptCommandText packageManager ["db", "migrate-dev"]],
              inTestWaspProjectDir [assertDirectoryDoesNotExist dbMigrationsDirInWaspProjectDir]
            ]
        ),
      TestCase
        "create-basic-with-piped-answers-fails"
        (sequence [waspCliNewWithPipedAnswersFails "wasp-app" basicStarterTemplate])
        -- FIXME(Franjo): These will fail because there "dev" opensaas template tag doesn't exist.
        -- We can't really test the `saas` template in `waspc` e2e tests.
        --   TestCase
        --   "create-saas"
        --   (sequence [createTestWaspProject SaaS]),
        -- TestCase
        --   "create-saas-interactive"
        --   (sequence [waspCliNewWithPipedAnswersFails "wasp-app" SaaS])
    ]
  where
    -- The project has the lockfile and the config files of its package
    -- manager, and no lockfile of another one.
    assertProjectIsSetUpForItsPackageManager :: ShellCommandBuilder WaspProjectContext ShellCommand
    assertProjectIsSetUpForItsPackageManager = do
      packageManager <- asks (.packageManager)
      let otherPackageManagers = filter (/= packageManager) supportedPackageManagers
      return
        $ intercalate " && "
        $ [assertAnyProjectRootFileExists packageManager.lockfiles]
          ++ map (assertAnyProjectRootFileExists . (: [])) (packageManager.configFiles ++ packageManager.sharedConfigFiles)
          ++ map assertProjectRootFileDoesNotExist (concatMap (.lockfiles) otherPackageManagers)

    assertAnyProjectRootFileExists :: [Path' (Rel ProjectRootDir) (File f)] -> ShellCommand
    assertAnyProjectRootFileExists files =
      "(" ++ intercalate " || " ["[ -f '" ++ SP.fromRelFile file ++ "' ]" | file <- files] ++ ")"

    assertProjectRootFileDoesNotExist :: Path' (Rel ProjectRootDir) (File f) -> ShellCommand
    assertProjectRootFileDoesNotExist file = "[ ! -f '" ++ SP.fromRelFile file ++ "' ]"

    devDbFileInWaspProjectDir =
      generatedAppDirInWaspProjectDir </> dbRootDirInGeneratedAppDir </> devDbFileInDbRootDir

    assertDirectoryExists :: Path' (Rel WaspProjectDir) (Dir d) -> ShellCommandBuilder WaspProjectContext ShellCommand
    assertDirectoryExists dir = return $ "[ -d '" ++ SP.fromRelDir dir ++ "' ]"

    assertDirectoryDoesNotExist :: Path' (Rel WaspProjectDir) (Dir d) -> ShellCommandBuilder WaspProjectContext ShellCommand
    assertDirectoryDoesNotExist dir = return $ "[ ! -d '" ++ SP.fromRelDir dir ++ "' ]"

    assertFileExists :: Path' (Rel WaspProjectDir) (File f) -> ShellCommandBuilder WaspProjectContext ShellCommand
    assertFileExists file = return $ "[ -f '" ++ SP.fromRelFile file ++ "' ]"
