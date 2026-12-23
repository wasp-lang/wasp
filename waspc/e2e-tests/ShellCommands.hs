{-# LANGUAGE DuplicateRecordFields #-}

module ShellCommands
  ( ShellCommand,
    ShellCommandBuilder (..),
    buildShellCommand,
    (~|),
    (~&&),
    (~?),
    waitUntil,
    writeToFile,
    appendToFile,
    replaceLineInFile,
    waspCliNewWithPipedAnswersFails,
    waspCliNewWithPackageManagerName,
    waspCliCompletion,
    waspCliVersion,
    waspCliTelemetry,
    waspCliNews,
    WaspProjectContext (..),
    appendToPrismaFile,
    setWaspDbToPSQL,
    waspCliDbStart,
    waspCliDbReset,
    waspCliDbSeed,
    waspCliDbSeedWithoutName,
    waspCliDbSeedWithoutNameFailsNonInteractively,
    waspCliCompile,
    waspCliDbMigrateDev,
    waspCliBuild,
    waspCliBuildStart,
    waspCliDev,
    waspCliClean,
    waspCliStudio,
    waspCliDbStudio,
    waspCliShowSpec,
    waspCliShowSpecJson,
    waspCliShowBuild,
    waspCliShowBuildJson,
    waspCliDeploy,
    installDependencies,
    useStrictInstallLayout,
    addDevelopmentPackages,
    executePackageBinary,
    runWaspScriptCommandText,
    updatePackageJson,
    makeStandalonePackageManagerProject,
    installOptionalFeaturePackages,
    installedWaspPeerDependencyVersion,
    useDevWaspNpmPackages,
    assertCommandOutputContains,
    assertCommandOutputContainsAll,
    assertCommandFails,
    assertCommandFailsWith,
    skipIfDockerDisabled,
    reportedDevDbVolumeName,
    reportedDevDbContainerId,
    waitUntilReportedDevDbIsReady,
    waitUntilReportedDevDbContainerIsRemoved,
    removeReportedDevDbVolume,
    createSeedFile,
    createFileInWaspProjectDir,
    replaceMainWaspTsFile,
    waspCliDockerfile,
    buildAndRemoveWaspProjectDockerImage,
    TestContext (..),
    inTestWaspProjectDir,
    createTestWaspProject,
    SnapshotTestContext (..),
    createSnapshotWaspProjectFromMinimalStarter,
    inSnapshotWaspProjectDir,
    copyContentsOfGitTrackedDirToSnapshotWaspProjectDir,
  )
where

import Control.Monad.Reader (MonadReader (ask), Reader, asks, runReader)
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Char8 qualified as C8
import Data.List (intercalate)
import Data.Map qualified as M
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import FileSystem (GitRootDir, SnapshotDir, TestCaseDir, gitRootFromSnapshotDir, seedsDirInWaspProjectDir, seedsFileInSeedsDir)
import StrongPath (Abs, Dir, File, File', Path', Rel, fromAbsDir, fromAbsFile, fromRelDir, fromRelFile, parent, (</>))
import System.FilePath (joinPath)
import Wasp.Cli.Command.CreateNewProject.AvailableTemplates (minimalStarterTemplate)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates (StarterTemplate)
import Wasp.Cli.DevWaspNpmPackages (devWaspNpmPackagesDirEnvVarName, devWaspNpmPackagesManifestFile)
import Wasp.Generator.DbGenerator.Common (dbMigrationsDirInDbRootDir, dbRootDirInGeneratedAppDir)
import Wasp.Generator.OptionalFeature.Common (OptionalFeature, getAllNpmDepsOfOptionalFeature, makeAddOptionalFeatureNpmDepsCommands)
import Wasp.Node.PackageManager
  ( DependencyType (..),
    PackageManager (..),
    bunPackageManager,
    makeAddPackagesCommand,
    makeInstallCommand,
    makeRunScriptCommand,
    npmPackageManager,
    pnpmPackageManager,
    showPackageManagerCommand,
  )
import Wasp.NpmPackageNames (waspNpmPackageName)
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir, generatedAppDirInDotWaspDir, mainWaspTsFileInWaspProjectDir)
import Wasp.Project.Db.Dev.Postgres qualified as Dev.Postgres
import Wasp.Project.Db.Migrations (dbMigrationsDirInWaspProjectDir)
import Wasp.Project.WaspNpmPackage (devTarballFilePattern)

-- TODO: In future, find a good way to test `wasp-cli dev`.

type ShellCommand = String

-- | Builds shell command with access and assumptions to some context.
-- e.g. 'WaspProjectContext' assumes commands are run from inside a Wasp project.
-- It also provides access to context details like the command execution directory.
newtype ShellCommandBuilder context a = ShellCommandBuilder (Reader context a)
  deriving (Functor, Applicative, Monad, MonadReader context)

buildShellCommand :: context -> ShellCommandBuilder context a -> a
buildShellCommand context (ShellCommandBuilder reader) = runReader reader context

-- Command utilities

-- | Pipe the output of one command into another.
(~|) :: ShellCommand -> ShellCommand -> ShellCommand
cmd1 ~| cmd2 = cmd1 ++ " | " ++ cmd2

infixl 7 ~|

-- | Execute the second command only if the first command succeeds.
(~&&) :: ShellCommand -> ShellCommand -> ShellCommand
cmd1 ~&& cmd2 = cmd1 ++ " && " ++ cmd2

infixl 6 ~&&

-- | Execute the second command only if the first command succeeds.
-- The command chain will continue regardless of whether the second command runs.
(~?) :: ShellCommand -> ShellCommand -> ShellCommand
(~?) condition command =
  "if " ++ condition ++ "; then " ++ command ++ " ;fi"

infixl 4 ~?

-- | Checks the condition right away, and then once per second until it
-- succeeds. Fails with the error message if it still doesn't succeed after the
-- given number of seconds.
waitUntil :: Int -> ShellCommand -> String -> ShellCommand
waitUntil timeoutSeconds condition errorMessage =
  "( i=0; until "
    ++ condition
    ++ "; do i=$((i+1)); [ \"$i\" -lt "
    ++ show timeoutSeconds
    ++ " ] || { echo "
    ++ show errorMessage
    ++ " >&2; exit 1; }; sleep 1; done )"

-- General commands

writeToFile :: Path' Abs (File a) -> T.Text -> ShellCommandBuilder context ShellCommand
writeToFile file fileContent = return $ createParentDir ~&& writeContentsToFile
  where
    createParentDir :: ShellCommand
    createParentDir = "mkdir -p " ++ fromAbsDir (parent file)

    writeContentsToFile :: ShellCommand
    writeContentsToFile = "printf %s " ++ base64FileContent ++ " | base64 -d > " ++ fromAbsFile file

    -- Using base64 encoding for file content helps us escape dealing with special characters.
    base64FileContent = C8.unpack . B64.encode . T.encodeUtf8 $ fileContent

appendToFile :: FilePath -> T.Text -> ShellCommandBuilder context ShellCommand
appendToFile fileName content =
  -- NOTE: Using `show` to preserve newlines in string.
  return $ "printf " ++ show (T.unpack content ++ "\n") ++ " >> " ++ fileName

replaceLineInFile :: FilePath -> Int -> String -> ShellCommandBuilder context ShellCommand
replaceLineInFile fileName lineNumber line =
  return $
    unwords ["awk", "'", ifLineNumberMatches, replaceWholeLine, printCurrentLine, "'", fileName, ">", tempFileName]
      ~&& unwords ["mv", tempFileName, fileName]
  where
    ifLineNumberMatches = "NR==" ++ show lineNumber
    replaceWholeLine = "{$0=" ++ show line ++ "}"
    printCurrentLine = "1"

    tempFileName = fileName ++ ".tmp"

-- | Pipes the answers into `wasp new`'s prompts. This is not supported: without
-- an interactive terminal, Wasp refuses to prompt and the command must fail.
waspCliNewWithPipedAnswersFails :: String -> StarterTemplate -> ShellCommandBuilder context ShellCommand
waspCliNewWithPipedAnswersFails appName starterTemplate =
  assertCommandFailsWithoutInteractiveTerminal "wasp new"
    $ return
    $ unwords ["printf", "\"" ++ appName ++ "\n" ++ show starterTemplate ++ "\n\""] ~| "$WASP_CLI_CMD new"

waspCliNewWithPackageManagerName :: String -> String -> StarterTemplate -> ShellCommandBuilder context ShellCommand
waspCliNewWithPackageManagerName packageManagerName appName starterTemplate =
  return $ unwords ["$WASP_CLI_CMD", "new", appName, "-t", show starterTemplate, "--package-manager", packageManagerName]

waspCliCompletion :: ShellCommandBuilder context ShellCommand
waspCliCompletion = return "$WASP_CLI_CMD completion"

waspCliVersion :: ShellCommandBuilder context ShellCommand
waspCliVersion = return "$WASP_CLI_CMD version"

waspCliTelemetry :: ShellCommandBuilder context ShellCommand
waspCliTelemetry = return "$WASP_CLI_CMD telemetry"

waspCliNews :: ShellCommandBuilder context ShellCommand
waspCliNews = return "$WASP_CLI_CMD news"

-- Wasp project commands

-- | Context for commands which are run from inside of a Wasp app project.
data WaspProjectContext = WaspProjectContext
  { waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    waspProjectName :: String,
    -- | The project is created with it, and the commands that go through a
    -- package manager use it.
    packageManager :: PackageManager
  }

waspCliNew :: WaspProjectContext -> StarterTemplate -> ShellCommandBuilder context ShellCommand
waspCliNew waspProjectContext =
  waspCliNewWithPackageManagerName waspProjectContext.packageManager.executableName waspProjectContext.waspProjectName

waspCliCompile :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliCompile = return "$WASP_CLI_CMD compile"

waspCliDev :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDev = return "$WASP_CLI_CMD dev"

waspCliBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliBuild = return "$WASP_CLI_CMD build"

-- TODO: improve args situation
waspCliBuildStart :: String -> ShellCommandBuilder WaspProjectContext ShellCommand
waspCliBuildStart args = return $ "$WASP_CLI_CMD build start " ++ args

waspCliClean :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliClean = return "$WASP_CLI_CMD clean"

waspCliDbStart :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDbStart = return "$WASP_CLI_CMD db start"

-- | We make the migration name deterministic by forcing it to be
-- @no-date-<migrationName>@, instead of usual @<date>-<migrationName>@.
-- This is important for snapshot testing as we don't want a different migration name each time.
-- Caveat: this does mean that we can't have two migrations with the same name in a project.
waspCliDbMigrateDev :: String -> ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDbMigrateDev migrationName = do
  context <- ask
  let waspMigrationsDir = context.waspProjectDir </> dbMigrationsDirInWaspProjectDir
      waspOutMigrationsDir =
        context.waspProjectDir
          </> dotWaspDirInWaspProjectDir
          </> generatedAppDirInDotWaspDir
          </> dbRootDirInGeneratedAppDir
          </> dbMigrationsDirInDbRootDir
   in return $
        unwords ["$WASP_CLI_CMD db migrate-dev --name", migrationName]
          ~&& replaceMigrationDatePrefix (fromAbsDir waspMigrationsDir)
          ~&& replaceMigrationDatePrefix (fromAbsDir waspOutMigrationsDir)
  where
    -- NOTE: We supress the `mv` error, because if we call `wasp db migrate-dev`
    -- when there is nothing to migrate, it succeeds but creates no files.
    -- The braces keep the `|| true` scoped to the `mv`: without them it would
    -- also swallow failures of everything chained with `&&` before it.
    replaceMigrationDatePrefix :: FilePath -> ShellCommand
    replaceMigrationDatePrefix migrationDirPath =
      unwords
        [ "{ mv",
          joinPath [migrationDirPath, "*" ++ migrationName],
          joinPath [migrationDirPath, "no-date-" ++ migrationName],
          "2>/dev/null || true ; }"
        ]

waspCliDbSeed :: String -> ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDbSeed seedName = return $ "$WASP_CLI_CMD db seed " ++ seedName

waspCliDbSeedWithoutName :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDbSeedWithoutName = return "$WASP_CLI_CMD db seed"

-- | With more than one seed and no name, `wasp db seed` has to ask which one to
-- run. Without an interactive terminal it must fail instead.
waspCliDbSeedWithoutNameFailsNonInteractively :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDbSeedWithoutNameFailsNonInteractively =
  assertCommandFailsWithoutInteractiveTerminal "wasp db seed" $
    (++ " < /dev/null") <$> waspCliDbSeedWithoutName

-- | Prisma refuses to run `migrate reset` when it detects an AI agent (e.g. when
-- the e2e tests are run from Claude Code), unless the consent env var is set.
-- The test only resets its own throwaway database, so we always consent.
waspCliDbReset :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDbReset =
  return "PRISMA_USER_CONSENT_FOR_DANGEROUS_AI_ACTION='Resetting the throwaway e2e test database' $WASP_CLI_CMD db reset --force"

waspCliDbStudio :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDbStudio = return "$WASP_CLI_CMD db studio"

waspCliShowSpec :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliShowSpec = return "$WASP_CLI_CMD show spec"

-- | Runs `wasp show spec --json` and asserts that stdout alone is valid JSON
-- with the expected {waspVersion, decls} envelope.
waspCliShowSpecJson :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliShowSpecJson =
  return $ "$WASP_CLI_CMD show spec --json" ~| "jq ."

waspCliShowBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliShowBuild = return "$WASP_CLI_CMD show build"

-- | Runs `wasp show build --json` and asserts that stdout alone is valid JSON.
waspCliShowBuildJson :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliShowBuildJson =
  return $ "$WASP_CLI_CMD show build --json" ~| "jq ."

waspCliDeploy :: [String] -> ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDeploy deployArgs = return $ unwords ("$WASP_CLI_CMD deploy" : deployArgs)

waspCliDockerfile :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliDockerfile = return "$WASP_CLI_CMD dockerfile"

waspCliStudio :: ShellCommandBuilder WaspProjectContext ShellCommand
waspCliStudio = return "$WASP_CLI_CMD studio"

installDependencies :: ShellCommandBuilder WaspProjectContext ShellCommand
installDependencies = asks $ showPackageManagerCommand . makeInstallCommand . (.packageManager)

-- | Makes the package manager install packages so that each one only finds the
-- packages it lists itself. pnpm does so by default.
useStrictInstallLayout :: ShellCommandBuilder WaspProjectContext ShellCommand
useStrictInstallLayout =
  asks (.packageManager) >>= \case
    packageManager
      | packageManager == npmPackageManager -> appendToFile ".npmrc" "install-strategy=linked"
      | packageManager == bunPackageManager -> appendToFile "bunfig.toml" "linker = \"isolated\""
      | otherwise -> return "true"

addDevelopmentPackages :: [String] -> ShellCommandBuilder WaspProjectContext ShellCommand
addDevelopmentPackages packageNames =
  asks $ \context -> showPackageManagerCommand $ makeAddPackagesCommand context.packageManager DevelopmentDependency packageNames

{- HLINT ignore executePackageBinary "Avoid npm and npx" -}

-- | Runs the executable of a package that the project has installed, e.g. `tsc`.
executePackageBinary :: String -> [String] -> ShellCommandBuilder WaspProjectContext ShellCommand
executePackageBinary binaryName binaryArgs =
  asks $ \context -> unwords $ executeCommand context.packageManager ++ binaryName : binaryArgs
  where
    executeCommand packageManager
      | packageManager == npmPackageManager = ["npx"]
      | packageManager == bunPackageManager = ["bunx"]
      | otherwise = [packageManager.executableName, "exec"]

-- | How Wasp tells the user to run a Wasp command through the project's `wasp` script.
runWaspScriptCommandText :: PackageManager -> [String] -> String
runWaspScriptCommandText packageManager = showPackageManagerCommand . makeRunScriptCommand packageManager "wasp"

-- | Changes the project's package.json with a jq filter.
updatePackageJson :: [String] -> String -> ShellCommand
updatePackageJson jqArgs jqFilter =
  unwords (["jq"] ++ jqArgs ++ ["'" ++ jqFilter ++ "'", "package.json", ">", "package.json.tmp"])
    ~&& "mv package.json.tmp package.json"

-- | A project copied out of the repo, e.g. an example, has no package manager
-- files of its own. Under pnpm it would join the repo's workspace, since the
-- test dir is inside the repo, so it gets its own workspace file, the one that
-- `wasp new` adds.
makeStandalonePackageManagerProject :: ShellCommandBuilder WaspProjectContext ShellCommand
makeStandalonePackageManagerProject =
  asks $ \context ->
    if context.packageManager == pnpmPackageManager
      then "cp \"$(git rev-parse --show-toplevel)/waspc/data/Cli/starters/package-managers/pnpm/pnpm-workspace.yaml\" ."
      else "true"

-- | Installs the packages of the features, at the versions that the project's
-- \@wasp/wasp asks for.
installOptionalFeaturePackages :: [OptionalFeature] -> ShellCommandBuilder WaspProjectContext ShellCommand
installOptionalFeaturePackages optionalFeatures =
  asks $ \context ->
    intercalate " && "
      $ map showPackageManagerCommand
      $ concatMap (makeAddOptionalFeatureNpmDepsCommands context.packageManager versionLookups) optionalFeatures
  where
    versionLookups =
      M.fromList
        [ (packageName, installedWaspPeerDependencyVersion packageName)
        | packageName <- concatMap getAllNpmDepsOfOptionalFeature optionalFeatures
        ]

-- | Shell substitution for the version range that the project's installed
-- \@wasp/wasp asks for the given package.
installedWaspPeerDependencyVersion :: String -> String
installedWaspPeerDependencyVersion packageName =
  "$(node --print \"require('" ++ waspNpmPackageName ++ "/package.json').peerDependencies['" ++ packageName ++ "']\")"

-- | Points the Wasp packages that the project lists (e.g. \@wasp/wasp and
-- \@wasp/test-utils) at their dev tarballs, and puts the tarballs into the
-- project. Projects copied from the repo, e.g. the examples, depend on the
-- packages through the repo's pnpm workspace, which the test dir isn't part
-- of. `wasp new` does the same for a new project (see
-- "Wasp.Cli.DevWaspNpmPackages").
useDevWaspNpmPackages :: ShellCommandBuilder WaspProjectContext ShellCommand
useDevWaspNpmPackages =
  return $
    ("cp \"" ++ devPackagesDir ++ "\"/" ++ devTarballFilePattern ++ " .")
      ~&& updatePackageJson
        ["--slurpfile", "manifest", "\"" ++ devPackagesDir ++ "/" ++ fromRelFile devWaspNpmPackagesManifestFile ++ "\""]
        pointListedPackagesAtDevTarballs
  where
    pointListedPackagesAtDevTarballs =
      "reduce ($manifest[0].tarballs | to_entries[]) as $tarball (.;"
        ++ " reduce (\"dependencies\", \"devDependencies\") as $section (.;"
        ++ " if .[$section][$tarball.key] then .[$section][$tarball.key] = \"file:./\\($tarball.value)\" else . end))"

    devPackagesDir = "$" ++ devWaspNpmPackagesDirEnvVarName

-- NOTE: Fragile, assumes line numbers do not change.
setWaspDbToPSQL :: ShellCommandBuilder WaspProjectContext ShellCommand
setWaspDbToPSQL = replaceLineInFile "schema.prisma" 2 "  provider = \"postgresql\""

appendToPrismaFile :: T.Text -> ShellCommandBuilder WaspProjectContext ShellCommand
appendToPrismaFile = appendToFile "schema.prisma"

createSeedFile :: String -> T.Text -> ShellCommandBuilder WaspProjectContext ShellCommand
createSeedFile fileName content = do
  context <- ask
  let seedDir = context.waspProjectDir </> seedsDirInWaspProjectDir
      seedFile = seedDir </> seedsFileInSeedsDir fileName

  writeToFile seedFile content

-- | Writes a file at a path in the Wasp project, creating directories as needed.
createFileInWaspProjectDir :: Path' (Rel WaspProjectDir) File' -> T.Text -> ShellCommandBuilder WaspProjectContext ShellCommand
createFileInWaspProjectDir file content = do
  context <- ask
  writeToFile (context.waspProjectDir </> file) content

replaceMainWaspTsFile :: T.Text -> ShellCommandBuilder WaspProjectContext ShellCommand
replaceMainWaspTsFile content = do
  context <- ask
  let mainWaspTsFile = context.waspProjectDir </> mainWaspTsFileInWaspProjectDir

  writeToFile mainWaspTsFile content

skipIfDockerDisabled :: ShellCommandBuilder context [ShellCommand] -> ShellCommandBuilder context [ShellCommand]
skipIfDockerDisabled commandsBuilder = do
  commands <- commandsBuilder
  return
    [ "if "
        ++ isDockerEnabledCondition
        ++ "; then "
        ++ foldr1 (~&&) commands
        ++ "; else "
        ++ logSkipMessage
        ++ "; fi"
    ]
  where
    logSkipMessage =
      "echo 'SKIPPED: Docker is disabled via the " ++ skipDockerEnvVarName ++ " environment variable.'"

-- | Builds and deletes the Docker image for a Wasp app.
-- Can be disabled via the 'skipDockerEnvVarName' environment variable.
buildAndRemoveWaspProjectDockerImage :: ShellCommandBuilder WaspProjectContext ShellCommand
buildAndRemoveWaspProjectDockerImage = do
  context <- ask
  let dockerImageTag = intercalate "-" ["waspc-e2e-tests", context.waspProjectName, context.packageManager.executableName]
   in return $
        isDockerEnabledCondition
          ~? unwords ["cd", fromAbsDir (context.waspProjectDir </> dotWaspDirInWaspProjectDir </> generatedAppDirInDotWaspDir)]
          ~&& unwords ["docker build --build-arg \"BUILDKIT_DOCKERFILE_CHECK=error=true\" -t", dockerImageTag, "."]
          ~&& unwords ["docker image rm", dockerImageTag]
          ~&& unwords ["cd", fromAbsDir context.waspProjectDir]

isDockerEnabledCondition :: ShellCommand
isDockerEnabledCondition = "[ -z \"$" ++ skipDockerEnvVarName ++ "\" ]"

skipDockerEnvVarName :: String
skipDockerEnvVarName = "WASP_E2E_TESTS_SKIP_DOCKER"

-- | Shell substitution for the dev database volume name Wasp printed to the given file.
reportedDevDbVolumeName :: FilePath -> String
reportedDevDbVolumeName outputFile =
  "$(grep -o -m 1 '" ++ Dev.Postgres.waspDevDbDockerVolumePrefix ++ "[^ ]*' " ++ outputFile ++ ")"

-- | Shell substitution for the ID of the running container that uses the dev
-- database volume Wasp printed to the given file.
reportedDevDbContainerId :: FilePath -> String
reportedDevDbContainerId outputFile =
  "\"$(docker ps -q --filter volume=" ++ reportedDevDbVolumeName outputFile ++ ")\""

-- | Waits until Wasp reports in the given file that the dev database is ready,
-- and fails if it doesn't after 180 seconds.
waitUntilReportedDevDbIsReady :: FilePath -> ShellCommand
waitUntilReportedDevDbIsReady outputFile =
  waitUntil
    180
    ("grep -q 'PostgreSQL dev database is ready' " ++ outputFile)
    "The dev database didn't report that it's ready."

-- | Waits until no container uses the dev database volume Wasp printed to the
-- given file, and fails with the given message if one still does after 30
-- seconds.
waitUntilReportedDevDbContainerIsRemoved :: FilePath -> String -> ShellCommand
waitUntilReportedDevDbContainerIsRemoved outputFile =
  waitUntil 30 ("[ -z \"$(docker ps -a -q --filter volume=" ++ reportedDevDbVolumeName outputFile ++ ")\" ]")

-- | Removes the dev database volume Wasp printed to the given file.
removeReportedDevDbVolume :: FilePath -> ShellCommandBuilder context ShellCommand
removeReportedDevDbVolume outputFile =
  return $ "docker volume rm \"" ++ reportedDevDbVolumeName outputFile ++ "\""

-- 'Test' specific commands

-- | Shell commands executed with this context are run from the 'FileSystem.TestCaseDir' directory.
data TestContext = TestContext
  { testCaseDir :: Path' Abs (Dir TestCaseDir),
    waspProjectContext :: WaspProjectContext
  }

inTestWaspProjectDir ::
  [ShellCommandBuilder WaspProjectContext ShellCommand] ->
  ShellCommandBuilder TestContext ShellCommand
inTestWaspProjectDir waspProjectCommandBuilders = do
  context <- ask
  return $
    unwords ["cd", fromAbsDir context.waspProjectContext.waspProjectDir]
      ~&& foldr1 (~&&) (buildShellCommand context.waspProjectContext $ sequence waspProjectCommandBuilders)
      ~&& unwords ["cd", fromAbsDir context.testCaseDir]

createTestWaspProject :: StarterTemplate -> ShellCommandBuilder TestContext ShellCommand
createTestWaspProject template = do
  context <- ask
  waspCliNew context.waspProjectContext template

assertCommandOutputContains ::
  ShellCommandBuilder context ShellCommand ->
  String ->
  ShellCommandBuilder context ShellCommand
assertCommandOutputContains commandBuilder marker =
  assertCommandOutputContainsAll commandBuilder [marker]

assertCommandOutputContainsAll ::
  ShellCommandBuilder context ShellCommand ->
  [String] ->
  ShellCommandBuilder context ShellCommand
assertCommandOutputContainsAll commandBuilder markers = do
  command <- commandBuilder
  let logFile = ".wasp-e2e-output.log"
      logCommandOutputToFile = command ++ " > " ++ logFile ++ " 2>&1"
      searchMarkerInLogFile marker = "grep -qF " ++ shellSingleQuote marker ++ " " ++ logFile
  return $ foldl (~&&) logCommandOutputToFile (searchMarkerInLogFile <$> markers)
  where
    shellSingleQuote input = "'" ++ concatMap escapeSingleQuote input ++ "'"

    escapeSingleQuote '\'' = "'\\''"
    escapeSingleQuote c = [c]

assertCommandFails ::
  ShellCommandBuilder context ShellCommand ->
  ShellCommandBuilder context ShellCommand
assertCommandFails = fmap negateCommand
  where
    negateCommand command = "! { " ++ command ++ "; }"

assertCommandFailsWith ::
  String ->
  ShellCommandBuilder context ShellCommand ->
  ShellCommandBuilder context ShellCommand
assertCommandFailsWith marker commandBuilder =
  assertCommandOutputContains (assertCommandFails commandBuilder) marker

-- | Asserts that a command that needs to prompt fails when stdin is not an
-- interactive terminal, and prints its usage so the user can pass the answers
-- as arguments instead.
assertCommandFailsWithoutInteractiveTerminal ::
  String ->
  ShellCommandBuilder context ShellCommand ->
  ShellCommandBuilder context ShellCommand
assertCommandFailsWithoutInteractiveTerminal commandName commandBuilder =
  assertCommandOutputContainsAll
    (assertCommandFails commandBuilder)
    ["it isn't running in an interactive terminal", "Usage: " ++ commandName]

-- 'SnapshotTest' specific commands

-- | Shell commands executed with this context are run from the 'FileSystem.SnapshotDir' directory.
data SnapshotTestContext = SnapshotTestContext
  { snapshotDir :: Path' Abs (Dir SnapshotDir),
    waspProjectContext :: WaspProjectContext
  }

createSnapshotWaspProjectFromMinimalStarter :: ShellCommandBuilder SnapshotTestContext ShellCommand
createSnapshotWaspProjectFromMinimalStarter = do
  context <- ask
  waspCliNew context.waspProjectContext minimalStarterTemplate

inSnapshotWaspProjectDir ::
  [ShellCommandBuilder WaspProjectContext ShellCommand] ->
  ShellCommandBuilder SnapshotTestContext ShellCommand
inSnapshotWaspProjectDir waspProjectCommandBuilders = do
  context <- ask
  return $
    unwords ["cd", fromAbsDir context.waspProjectContext.waspProjectDir]
      ~&& foldr1 (~&&) (snapshotWaspProjectCommands context)
      ~&& ("cd " ++ fromAbsDir context.snapshotDir)
  where
    snapshotWaspProjectCommands :: SnapshotTestContext -> [ShellCommand]
    snapshotWaspProjectCommands snapshotTestContext =
      buildShellCommand snapshotTestContext.waspProjectContext $ sequence waspProjectCommandBuilders

copyContentsOfGitTrackedDirToSnapshotWaspProjectDir ::
  Path' (Rel GitRootDir) (Dir srcDir) ->
  ShellCommandBuilder SnapshotTestContext ShellCommand
copyContentsOfGitTrackedDirToSnapshotWaspProjectDir srcDirFromGitRootDir = do
  context <- ask
  let snapshotWaspProjectDir = context.waspProjectContext.waspProjectDir

      listRelPathsOfGitTrackedFilesInSrcDir :: ShellCommand =
        "git -C " ++ fromRelDir gitRootFromSnapshotDir ++ " ls-files " ++ fromRelDir srcDirFromGitRootDir
      -- Remove the relative prefix from each path so that files get copied into the destination dir directly.
      -- e.g. `../../../../examples/todoApp/file.txt` -> `file.txt`
      stripSrcDirRelPrefixFromPaths :: ShellCommand =
        "sed 's#^" ++ fromRelDir srcDirFromGitRootDir ++ "##'"
      copyFromSrcDirToSnapshotWaspProjectDir :: ShellCommand =
        "rsync -a --files-from=- " ++ fromRelDir (gitRootFromSnapshotDir </> srcDirFromGitRootDir) ++ " " ++ fromAbsDir snapshotWaspProjectDir
   in return $
        unwords ["mkdir -p", fromAbsDir snapshotWaspProjectDir]
          ~&& listRelPathsOfGitTrackedFilesInSrcDir
          ~| stripSrcDirRelPrefixFromPaths
          ~| copyFromSrcDirToSnapshotWaspProjectDir
