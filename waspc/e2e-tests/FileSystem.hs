module FileSystem
  ( GitRootDir,
    WaspcDir,
    getWaspcDirPath,
    waspCliDevToolInWaspcDir,
    devWaspNpmPackagesDirInWaspcDir,
    SeedsDir,
    seedsDirInWaspProjectDir,
    seedsFileInSeedsDir,
    TestOutputsDir,
    TestLogFile,
    TestCaseDir,
    testCaseDirInTestOutputsDir,
    testCaseLogFileInTestCaseDir,
    getTestCaseDir,
    getTestOutputsDir,
    SnapshotType (..),
    SnapshotsDir,
    SnapshotDir,
    SnapshotFileListManifestFile,
    SnapshotFile,
    getSnapshotsDir,
    getSnapshotName,
    snapshotDirInSnapshotsDir,
    snapshotDirInGitRootDir,
    snapshotLogFileInSnapshotsDir,
    gitRootFromSnapshotDir,
    snapshotFileListManifestFileInSnapshotDir,
  )
where

import Control.Monad (unless)
import Data.Functor ((<&>))
import Data.Maybe (fromJust)
import StrongPath (Abs, Dir, File, File', Path', Rel, parseRelDir, parseRelFile, reldir, relfile, (</>))
import qualified StrongPath as SP
import System.Directory (getCurrentDirectory)
import System.FilePath (joinPath, takeFileName)
import TestPackageManagers (defaultTestPackageManager)
import Wasp.Node.PackageManager (PackageManager (..))
import Wasp.Project (WaspProjectDir)

data GitRootDir

data WaspcDir

getWaspcDirPath :: IO (Path' Abs (Dir WaspcDir))
getWaspcDirPath = do
  -- NOTE: Cabal launches `cabal test` from root of the project, so this should always be some absolute path to waspc.
  absCwd <- getCurrentDirectory
  -- Just a little extra safeguard here since we are doing destructive file ops.
  unless (takeFileName absCwd == "waspc") (error "Expecting test process to be invoked from waspc dir")
  SP.parseAbsDir absCwd

waspCliDevToolInWaspcDir :: Path' (Rel WaspcDir) File'
waspCliDevToolInWaspcDir = [relfile|tools/wasp-cli-dev|]

data DevWaspNpmPackagesDir

-- | Where `mise run build:dev-packages` packs the dev Wasp npm packages
-- (see "Wasp.Cli.DevWaspNpmPackages").
devWaspNpmPackagesDirInWaspcDir :: Path' (Rel WaspcDir) (Dir DevWaspNpmPackagesDir)
devWaspNpmPackagesDirInWaspcDir = [reldir|.dev-packages|]

waspcDirInGitRootDir :: Path' (Rel GitRootDir) (Dir WaspcDir)
waspcDirInGitRootDir = [reldir|waspc|]

-- | The directory where all test outputs are created.
data TestOutputsDir

getTestOutputsDir :: IO (Path' Abs (Dir TestOutputsDir))
getTestOutputsDir = getWaspcDirPath <&> (</> testsOutputsDirInWaspcDir)

testsOutputsDirInWaspcDir :: Path' (Rel WaspcDir) (Dir TestOutputsDir)
testsOutputsDirInWaspcDir = [reldir|e2e-tests/test-outputs|]

-- WaspProject file system

data SeedsDir

seedsDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir SeedsDir)
seedsDirInWaspProjectDir = [reldir|src/db|]

seedsFileInSeedsDir :: String -> Path' (Rel SeedsDir) File'
seedsFileInSeedsDir = fromJust . parseRelFile

data TestLogFile

-- 'Test' tests file system

-- | A directory inside the 'TestOutputsDir' where outputs of a specific e2e test case are stored.
data TestCaseDir

-- | Get the directory for a specific test case: test-outputs/{packageManager}/{testName}/{testCaseName}
getTestCaseDir :: PackageManager -> String -> String -> IO (Path' Abs (Dir TestCaseDir))
getTestCaseDir packageManager testName testCaseName = do
  testOutputsDir <- getTestOutputsDir
  return $ testOutputsDir </> testCaseDirInTestOutputsDir packageManager testName testCaseName

testCaseDirInTestOutputsDir :: PackageManager -> String -> String -> Path' (Rel TestOutputsDir) (Dir TestCaseDir)
testCaseDirInTestOutputsDir packageManager testName testCaseName =
  fromJust . parseRelDir $ joinPath [packageManager.executableName, testName, testCaseName]

testCaseLogFileInTestCaseDir :: Path' (Rel TestCaseDir) (File TestLogFile)
testCaseLogFileInTestCaseDir = [relfile|output.log|]

-- 'SnapshotTest' tests file system
--
data SnapshotType = Golden | Current

instance Show SnapshotType where
  show Golden = "golden"
  show Current = "current"

-- | The directory inside 'TestOutputsDir' where all `SnapshotDir`s are stored.
data SnapshotsDir

-- | The directory inside a 'SnapshotsDir' where a snapshot is stored.
-- The snapshot is either a "golden" (expected) or a "current" (actual) snapshot.
-- It follows a @<snapshot-name>-<snapshot-type>@ naming convention.
-- e.g. @testName-golden@, @kitchen-sink-current@, @wasp-compile-npm-golden@
data SnapshotDir

-- | The snapshots of the default package manager go by the name of the
-- snapshot test, and the ones of another package manager add its name to it.
-- The snapshot dirs of all package managers are siblings, since
-- 'gitRootFromSnapshotDir' counts on their depth.
getSnapshotName :: PackageManager -> String -> String
getSnapshotName packageManager snapshotTestName
  | packageManager == defaultTestPackageManager = snapshotTestName
  | otherwise = snapshotTestName ++ "-" ++ packageManager.executableName

-- | Represent any file inside of a 'SnapshotDir'.
data SnapshotFile

-- | The file inside of a 'SnapshotDir'.
-- Lists all files that should exist in the 'SnapshotDir' directory.
data SnapshotFileListManifestFile

getSnapshotsDir :: IO (Path' Abs (Dir SnapshotsDir))
getSnapshotsDir = getTestOutputsDir <&> (</> snapshotsDirInE2eTests)

snapshotsDirInE2eTests :: Path' (Rel TestOutputsDir) (Dir SnapshotsDir)
snapshotsDirInE2eTests = [reldir|snapshots|]

snapshotDirInSnapshotsDir :: String -> SnapshotType -> Path' (Rel SnapshotsDir) (Dir SnapshotDir)
snapshotDirInSnapshotsDir snapshotName snapshotType = (fromJust . parseRelDir) (snapshotName ++ "-" ++ show snapshotType)

-- | A log file for a snapshot test, kept as a sibling of the snapshot dir so
-- it doesn't pollute the snapshot's file-list / content comparison against golden.
snapshotLogFileInSnapshotsDir :: String -> Path' (Rel SnapshotsDir) (File TestLogFile)
snapshotLogFileInSnapshotsDir snapshotName = fromJust . parseRelFile $ snapshotName ++ ".log"

snapshotFileListManifestFileInSnapshotDir :: Path' (Rel SnapshotDir) (File SnapshotFileListManifestFile)
snapshotFileListManifestFileInSnapshotDir = [relfile|snapshot-file-list.manifest|]

-- | Inverse of 'gitRootFromSnapshotDir'.
-- NOTE: If you change this function, change the other one too.
snapshotDirInGitRootDir :: String -> SnapshotType -> Path' (Rel GitRootDir) (Dir SnapshotDir)
snapshotDirInGitRootDir snapshotName snapshotType =
  waspcDirInGitRootDir
    </> testsOutputsDirInWaspcDir
    </> snapshotsDirInE2eTests
    </> snapshotDirInSnapshotsDir snapshotName snapshotType

-- | Inverse of 'snapshotDirInGitRootDir'.
-- NOTE: If you change this function, change the other one too.
gitRootFromSnapshotDir :: Path' (Rel SnapshotDir) (Dir GitRootDir)
gitRootFromSnapshotDir = [reldir|../../../../../|]
