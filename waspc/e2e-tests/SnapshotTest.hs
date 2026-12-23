{-# LANGUAGE DuplicateRecordFields #-}

module SnapshotTest
  ( SnapshotTest,
    makeSnapshotTest,
    makeSnapshotTestWithPackageManagerFiles,
    getSnapshotTestPackageManagers,
    testTreeFromSnapshotTest,
  )
where

import Control.Exception (bracket)
import Control.Monad (filterM)
import Data.Aeson qualified as Aeson
import Data.Aeson.Encode.Pretty qualified as AesonPretty
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.List (isInfixOf, sort)
import Data.Maybe (fromJust)
import FileSystem
  ( SnapshotDir,
    SnapshotFile,
    SnapshotFileListManifestFile,
    SnapshotType (..),
    TestLogFile,
    getSnapshotName,
    getSnapshotsDir,
    snapshotDirInSnapshotsDir,
    snapshotFileListManifestFileInSnapshotDir,
    snapshotLogFileInSnapshotsDir,
  )
import ShellCommands (ShellCommand, ShellCommandBuilder, SnapshotTestContext (..), WaspProjectContext (..), buildShellCommand, (~&&))
import StrongPath (Abs, Dir, File, Path', Rel, reldir, (</>))
import StrongPath qualified as SP
import System.Directory (doesFileExist)
import System.Directory.Recursive (getDirFiltered)
import System.Exit (ExitCode (..))
import System.FilePath (equalFilePath, isExtensionOf, makeRelative, splitDirectories, takeFileName)
import System.FilePath qualified as FP
import System.Process (CreateProcess (..), StdStream (..), callCommand, createProcess, interruptProcessGroupOf, shell, waitForProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsFileDiff)
import TestLogging (formatCommandFailure, openLogForCommand)
import TestPackageManagers (defaultTestPackageManager)
import Wasp.Node.PackageManager (PackageManager (..), supportedPackageManagers)
import Wasp.Project.Common (WaspProjectDir)

data SnapshotTest = SnapshotTest
  { name :: String,
    shellCommandBuilder :: ShellCommandBuilder SnapshotTestContext [ShellCommand],
    hasPackageManagerFilesSnapshots :: Bool
  }

makeSnapshotTest :: String -> [ShellCommandBuilder SnapshotTestContext ShellCommand] -> SnapshotTest
makeSnapshotTest name shellCommandBuilders =
  SnapshotTest
    { name,
      shellCommandBuilder = sequence shellCommandBuilders,
      hasPackageManagerFilesSnapshots = False
    }

-- | Like 'makeSnapshotTest', but the test also has a small golden snapshot
-- for each package manager other than the default one. It holds only the
-- files that differ between package managers.
makeSnapshotTestWithPackageManagerFiles :: String -> [ShellCommandBuilder SnapshotTestContext ShellCommand] -> SnapshotTest
makeSnapshotTestWithPackageManagerFiles name shellCommandBuilders =
  (makeSnapshotTest name shellCommandBuilders) {hasPackageManagerFilesSnapshots = True}

-- | The package managers a snapshot test always runs with: the default one,
-- and for a test with small package manager snapshots every other one too.
getSnapshotTestPackageManagers :: SnapshotTest -> [PackageManager]
getSnapshotTestPackageManagers snapshotTest =
  defaultTestPackageManager
    : [ packageManager
      | snapshotTest.hasPackageManagerFilesSnapshots,
        packageManager <- supportedPackageManagers,
        packageManager /= defaultTestPackageManager
      ]

-- | Prepares a 'SnapshotTest' (executing shell commands and generating snapshots),
--  and then creates a test tree for comparing the generated files to the "golden" (expected) versions.
testTreeFromSnapshotTest :: PackageManager -> SnapshotTest -> IO TestTree
testTreeFromSnapshotTest packageManager = fmap createSnapshotTestTree . prepareSnapshotTestData packageManager

-- | The full golden snapshots hold what the default package manager produces.
-- For another one, only the files that the package manager decides are compared.
data SnapshotComparison = CompareAllFiles | ComparePackageManagerFiles

getSnapshotComparison :: PackageManager -> SnapshotComparison
getSnapshotComparison packageManager
  | packageManager == defaultTestPackageManager = CompareAllFiles
  | otherwise = ComparePackageManagerFiles

isComparedSnapshotFile :: SnapshotComparison -> Path' Abs (Dir SnapshotDir) -> Path' Abs (File SnapshotFile) -> Bool
isComparedSnapshotFile comparison snapshotDir snapshotFile = case comparison of
  CompareAllFiles -> True
  ComparePackageManagerFiles -> fileInSnapshotDir `elem` (manifestFileInSnapshotDir : packageManagerFilesInSnapshotDir)
  where
    fileInSnapshotDir = makeRelative (SP.fromAbsDir snapshotDir) (SP.fromAbsFile snapshotFile)
    manifestFileInSnapshotDir = SP.fromRelFile snapshotFileListManifestFileInSnapshotDir

    packageManagerFilesInSnapshotDir =
      map (SP.fromRelDir waspProjectDirInSnapshotDir FP.</>) $
        ["package.json", "README.md", "AGENTS.md", ".npmrc", ".wasp/out/Dockerfile"]
          ++ concatMap (\packageManager -> map SP.fromRelFile $ packageManager.configFiles ++ packageManager.sharedConfigFiles ++ packageManager.lockfiles) supportedPackageManagers

waspProjectDirInSnapshotDir :: Path' (Rel SnapshotDir) (Dir WaspProjectDir)
waspProjectDirInSnapshotDir = [reldir|wasp-app|]

-- | Data needed to create a snapshot test tree.
data SnapshotTestData = SnapshotTestData
  { name :: String,
    currentSnapshotDir :: Path' Abs (Dir SnapshotDir),
    goldenSnapshotDir :: Path' Abs (Dir SnapshotDir),
    currentSnapshotFilesForContentCheck :: [Path' Abs (File SnapshotFile)]
  }

prepareSnapshotTestData :: PackageManager -> SnapshotTest -> IO SnapshotTestData
prepareSnapshotTestData packageManager snapshotTest = do
  snapshotsDir <- getSnapshotsDir
  let snapshotName = getSnapshotName packageManager snapshotTest.name
      comparison = getSnapshotComparison packageManager
      goldenSnapshotDir = snapshotsDir </> snapshotDirInSnapshotsDir snapshotName Golden
      currentSnapshotDir = snapshotsDir </> snapshotDirInSnapshotsDir snapshotName Current
      currentSnapshotFileListManifestFile = currentSnapshotDir </> snapshotFileListManifestFileInSnapshotDir
      logFile = snapshotsDir </> snapshotLogFileInSnapshotsDir snapshotName

  setupSnapshotTestEnvironment currentSnapshotDir goldenSnapshotDir
  executeSnapshotTestCommand packageManager snapshotTest currentSnapshotDir logFile
  generateSnapshotFileListManifest comparison currentSnapshotDir currentSnapshotFileListManifestFile
  currentSnapshotFilesForContentCheck <- getNormalizedSnapshotFilesForContentCheck comparison currentSnapshotDir

  return
    SnapshotTestData
      { name = snapshotName,
        currentSnapshotDir,
        goldenSnapshotDir,
        currentSnapshotFilesForContentCheck
      }

createSnapshotTestTree :: SnapshotTestData -> TestTree
createSnapshotTestTree snapshotTestData =
  testGroup
    snapshotTestData.name
    ( defineSnapshotTestCases
        snapshotTestData.currentSnapshotDir
        snapshotTestData.goldenSnapshotDir
        snapshotTestData.currentSnapshotFilesForContentCheck
    )

-- | Sets up the snapshot test environment by:
-- 1. Removing any existing files in the current snapshot directory from a prior test run.
-- 2. Ensuring the current and golden snapshot directories exist.
setupSnapshotTestEnvironment :: Path' Abs (Dir SnapshotDir) -> Path' Abs (Dir SnapshotDir) -> IO ()
setupSnapshotTestEnvironment currentSnapshotDir goldenSnapshotDir = do
  callCommand $ "rm -rf " ++ SP.fromAbsDir currentSnapshotDir

  callCommand $ "mkdir " ++ SP.fromAbsDir currentSnapshotDir
  callCommand $ "mkdir -p " ++ SP.fromAbsDir goldenSnapshotDir

executeSnapshotTestCommand :: PackageManager -> SnapshotTest -> Path' Abs (Dir SnapshotDir) -> Path' Abs (File TestLogFile) -> IO ()
executeSnapshotTestCommand packageManager snapshotTest snapshotDir logFile =
  callCommandInProcessGroup fullCommand logFile snapshotTest.name
  where
    fullCommand :: ShellCommand
    fullCommand = "cd " ++ SP.fromAbsDir snapshotDir ~&& snapshotTestCommand

    snapshotTestCommand :: ShellCommand
    snapshotTestCommand = foldr1 (~&&) $ buildShellCommand snapshotTestContext snapshotTest.shellCommandBuilder

    snapshotTestContext :: SnapshotTestContext
    snapshotTestContext = SnapshotTestContext {snapshotDir, waspProjectContext}

    waspProjectContext :: WaspProjectContext
    waspProjectContext =
      WaspProjectContext
        { waspProjectDir = snapshotDir </> waspProjectDirInSnapshotDir,
          waspProjectName = "wasp-app",
          packageManager
        }

generateSnapshotFileListManifest :: SnapshotComparison -> Path' Abs (Dir SnapshotDir) -> Path' Abs (File SnapshotFileListManifestFile) -> IO ()
generateSnapshotFileListManifest comparison snapshotDir snapshotFileListManifestFile =
  getSnapshotFilesForExistenceCheck >>= writeSnapshotFileListManifest
  where
    getSnapshotFilesForExistenceCheck :: IO [Path' Abs (File SnapshotFile)]
    getSnapshotFilesForExistenceCheck =
      filter (isComparedSnapshotFile comparison snapshotDir)
        <$> ( getDirFiltered (return . filterIgnoredFilePaths) (SP.fromAbsDir snapshotDir)
                >>= filterM doesFileExist -- only files, no directories
                >>= mapM SP.parseAbsFile
            )
      where
        filterIgnoredFilePaths =
          keepUnlessMatched
            ( map isBasenameOf [".DS_Store", "node_modules"]
                ++ [ -- The project lock file persists by design and contains the PID
                     -- of the last Wasp command, which is not deterministic.
                     isSubpathOf ".wasp/.projectlock",
                     isExtensionOf ".tgz"
                   ]
            )

    -- Creates a deterministic manifest of files that should exist in the snapshot.
    -- File paths are normalized to relative paths and sorted.
    writeSnapshotFileListManifest :: [Path' Abs (File SnapshotFile)] -> IO ()
    writeSnapshotFileListManifest =
      writeFile (SP.fromAbsFile snapshotFileListManifestFile) . unlines . sort . map normalizeFile
      where
        normalizeFile = makeRelative (SP.fromAbsDir snapshotDir) . SP.fromAbsFile

getNormalizedSnapshotFilesForContentCheck :: SnapshotComparison -> Path' Abs (Dir SnapshotDir) -> IO [Path' Abs (File SnapshotFile)]
getNormalizedSnapshotFilesForContentCheck comparison snapshotDir = do
  snapshotFiles <- getSnapshotFilesForContentCheck
  normalizeJsonFiles snapshotFiles
  return snapshotFiles
  where
    getSnapshotFilesForContentCheck :: IO [Path' Abs (File SnapshotFile)]
    getSnapshotFilesForContentCheck =
      filter (isComparedSnapshotFile comparison snapshotDir)
        <$> ( getDirFiltered (return . filterIgnoredFilePaths) (SP.fromAbsDir snapshotDir)
                >>= filterM doesFileExist -- only files, no directories
                >>= mapM SP.parseAbsFile
            )
      where
        filterIgnoredFilePaths =
          keepUnlessMatched
            ( map
                isBasenameOf
                [ ".DS_Store",
                  "CLAUDE.md",
                  "node_modules",
                  "dev.db",
                  "dev.db-journal",
                  ".gitignore",
                  ".waspinfo",
                  "tsconfig.wasp.tsbuildinfo",
                  "tsconfig.src.tsbuildinfo",
                  "dist"
                ]
                ++ [ -- What `tsc` emits for the user's code. Like the SDK's `dist`,
                     -- it's TypeScript's output, not Wasp's.
                     isSubpathOf ".wasp/out/user",
                     -- The project lock file persists by design and contains the PID
                     -- of the last Wasp command, which is not deterministic.
                     isSubpathOf ".wasp/.projectlock",
                     isExtensionOf ".tgz"
                   ]
                ++ map (isBasenameOf . SP.fromRelFile) (concatMap (.lockfiles) supportedPackageManagers)
            )

    -- Normalizes the JSON files that differ between machines. It reformats
    -- @package.json@ files (ref: https://github.com/wasp-lang/wasp/issues/482).
    normalizeJsonFiles :: [Path' Abs (File file)] -> IO ()
    normalizeJsonFiles snapshotFiles =
      mapM_ (normalizeJsonFile formatPackageJson) $ filter isPackageJsonFile snapshotFiles
      where
        normalizeJsonFile :: (Aeson.Value -> BSL.ByteString) -> Path' Abs (File file) -> IO ()
        normalizeJsonFile format jsonFile =
          BS.readFile (SP.fromAbsFile jsonFile)
            >>= BSL.writeFile (SP.fromAbsFile jsonFile) . format . unsafeDecodeJson

        isPackageJsonFile :: Path' Abs (File file) -> Bool
        isPackageJsonFile = equalFilePath "package.json" . takeFileName . SP.fromAbsFile

        unsafeDecodeJson :: BS.ByteString -> Aeson.Value
        unsafeDecodeJson = fromJust . Aeson.decodeStrict

        formatPackageJson :: Aeson.Value -> BSL.ByteString
        formatPackageJson =
          AesonPretty.encodePretty'
            AesonPretty.Config
              { AesonPretty.confIndent = AesonPretty.Spaces 2,
                AesonPretty.confCompare = compare,
                AesonPretty.confNumFormat = AesonPretty.Generic,
                AesonPretty.confTrailingNewline = True
              }

defineSnapshotTestCases ::
  Path' Abs (Dir SnapshotDir) ->
  Path' Abs (Dir SnapshotDir) ->
  [Path' Abs (File SnapshotFile)] ->
  [TestTree]
defineSnapshotTestCases currentSnapshotDir goldenSnapshotDir currentSnapshotFiles =
  map defineSnapshotTestCase currentSnapshotFiles
  where
    defineSnapshotTestCase :: Path' Abs (File SnapshotFile) -> TestTree
    defineSnapshotTestCase currentSnapshotFile =
      goldenVsFileDiff
        (SP.fromAbsFile currentSnapshotFile)
        (\goldenFilePath currentFilePath -> ["diff", "-u", goldenFilePath, currentFilePath])
        (SP.fromAbsFile $ mapCurrentToGoldenSnapshotFile currentSnapshotFile)
        (SP.fromAbsFile currentSnapshotFile)
        (return ())

    mapCurrentToGoldenSnapshotFile :: Path' Abs (File SnapshotFile) -> Path' Abs (File SnapshotFile)
    mapCurrentToGoldenSnapshotFile currentSnapshotFile =
      goldenSnapshotDir </> fromJust (SP.parseRelFile relSnapshotFilePath)
      where
        relSnapshotFilePath = makeRelative (SP.fromAbsDir currentSnapshotDir) (SP.fromAbsFile currentSnapshotFile)

type FilePathFilter = FilePath -> Bool

keepUnlessMatched :: [FilePathFilter] -> FilePathFilter
keepUnlessMatched filters filePath = not $ any ($ filePath) filters

isBasenameOf :: FilePath -> FilePathFilter
isBasenameOf basename filePath = basename == takeFileName filePath

isSubpathOf :: FilePath -> FilePathFilter
isSubpathOf subPath filePath = splitDirectories subPath `isInfixOf` splitDirectories filePath

-- | Interruptible version of callCommand that terminates the entire process tree on async exception.
-- Uses process groups so that when a thread is cancelled (e.g., when another concurrent test fails),
-- all child processes are also terminated rather than continuing to run.
callCommandInProcessGroup :: String -> Path' Abs (File TestLogFile) -> String -> IO ()
callCommandInProcessGroup cmd logFile testName = do
  (logOut, logErr) <- openLogForCommand logFile testName cmd
  bracket
    ( createProcess
        (shell cmd)
          { create_group = True,
            std_out = UseHandle logOut,
            std_err = UseHandle logErr
          }
    )
    (\(_, _, _, ph) -> interruptProcessGroupOf ph)
    ( \(_, _, _, ph) -> do
        exitCode <- waitForProcess ph
        case exitCode of
          ExitSuccess -> return ()
          ExitFailure code -> fail =<< formatCommandFailure code logFile
    )
