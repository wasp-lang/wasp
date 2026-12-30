-- | Snapshot tests compare the files their steps produce (the current snapshot)
-- to the files they're expected to produce (the golden snapshot).
--
-- Snapshots are compared in two ways:
--
--   1. By existence: the manifest file lists every file in the snapshot and
--      is itself part of the snapshot.
--   2. By content: files that are deterministic must be identical.
module E2E.Snapshot
  ( snapshotTest,
  )
where

import Control.Exception (IOException, catch, throwIO)
import Control.Monad (filterM, forM_, unless)
import Data.Aeson qualified as Aeson
import Data.Aeson.Encode.Pretty qualified as AesonPretty
import Data.Algorithm.Diff (getGroupedDiff)
import Data.Algorithm.DiffOutput (ppDiff)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.List (isInfixOf, sort)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import E2E.SuiteEnv (TestSuiteEnv (..))
import E2E.TestM (TestM, TestPaths (..), runTestSteps)
import E2E.TestTree (claimOutputDir, withTestSuiteEnv)
import StrongPath qualified as SP
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removePathForcibly)
import System.Directory.Recursive (getDirFiltered)
import System.FilePath (isExtensionOf, makeRelative, splitDirectories, takeDirectory, takeFileName, (</>))
import System.IO.Error (doesNotExistErrorType, mkIOError)
import Test.Tasty (TestTree)
import Test.Tasty.Golden.Advanced (goldenTest)
import Wasp.Cli.ProjectLock.Handle (projectLockFileInWaspProjectDir)
import Wasp.NodePackageFFI (InstallablePackage (WaspSpecPackage), getPackageInstallationPathInProject)

-- | A test whose steps run in the @<name>-current@ snapshot dir. When they
-- succeed, everything they leave behind is compared to the @<name>-golden@
-- snapshot dir.
--
-- The golden snapshot is created when it doesn't exist (unless the tests run
-- with @--no-create@, as @mise run test:waspc:e2e@ does without @--accept@),
-- and replaced with the current one when they differ and the tests run with
-- @--accept@.
--
-- The whole snapshot is a single test, since we only know which files it has
-- after its steps run.
snapshotTest :: String -> TestM a -> TestTree
snapshotTest name steps =
  withTestSuiteEnv $ \testSuiteEnv ->
    let goldenSnapshotDir = getSnapshotsDir testSuiteEnv </> snapshotDirName name Golden
     in claimOutputDir [snapshotsDirInTestOutputsDir, snapshotDirName name Current] $
          goldenTest
            name
            (readGoldenSnapshot goldenSnapshotDir)
            (runStepsAndReadCurrentSnapshot testSuiteEnv name steps)
            compareSnapshots
            (`writeGoldenSnapshot` goldenSnapshotDir)

-- | Contains the current and golden snapshot dirs, and the logs of the
-- snapshot tests.
getSnapshotsDir :: TestSuiteEnv -> FilePath
getSnapshotsDir testSuiteEnv = testSuiteEnv.testOutputsDir </> snapshotsDirInTestOutputsDir

snapshotsDirInTestOutputsDir :: FilePath
snapshotsDirInTestOutputsDir = "snapshots"

data SnapshotType = Golden | Current

-- | Snapshot dirs are named after the test, not after its groups, e.g.
-- @wasp-new-current@ and @wasp-new-golden@.
snapshotDirName :: String -> SnapshotType -> FilePath
snapshotDirName name snapshotType = name ++ "-" ++ suffix
  where
    suffix = case snapshotType of
      Golden -> "golden"
      Current -> "current"

-- | The bytes of each content-checked file, keyed by its path relative to the
-- snapshot dir, sorted by path.
type Snapshot = [(FilePath, BS.ByteString)]

runStepsAndReadCurrentSnapshot :: TestSuiteEnv -> String -> TestM a -> IO Snapshot
runStepsAndReadCurrentSnapshot testSuiteEnv name steps = do
  let snapshotsDir = getSnapshotsDir testSuiteEnv
      currentSnapshotDir = snapshotsDir </> snapshotDirName name Current
      -- The log is next to the snapshot dir, so it isn't part of the snapshot.
      testPaths = TestPaths {workingDir = currentSnapshotDir, logFile = snapshotsDir </> name ++ ".log"}
  _ <- runTestSteps testSuiteEnv name testPaths steps
  writeManifest currentSnapshotDir
  normalizePackageJsonFiles currentSnapshotDir
  readSnapshot currentSnapshotDir

-- | A golden snapshot exists when its dir does, and is valid when it has a
-- manifest. When the dir is missing, we tell tasty-golden the golden snapshot
-- doesn't exist, so it creates it.
--
-- A golden snapshot dir without a manifest (e.g. after a bad merge) fails the
-- test instead, so that its other files still count. tasty-golden creates the
-- golden snapshot on a does-not-exist 'IOError', fails on other 'IOError's
-- (like the one 'fail' throws), and accepts the current snapshot on any other
-- exception.
--
-- Reading the files of an existing golden snapshot can fail with a
-- does-not-exist error too, e.g. when one is deleted while we read them. We
-- turn those into other errors, so that tasty-golden doesn't take them for a
-- missing golden snapshot, and overwrite it.
readGoldenSnapshot :: FilePath -> IO Snapshot
readGoldenSnapshot goldenSnapshotDir = do
  let manifestFile = goldenSnapshotDir </> manifestFileName
  manifestExists <- doesFileExist manifestFile
  goldenSnapshotDirExists <- doesDirectoryExist goldenSnapshotDir
  unless manifestExists $
    if goldenSnapshotDirExists
      then fail $ "The golden snapshot has no " ++ manifestFileName ++ ". Restore it, or delete " ++ goldenSnapshotDir ++ " to create the golden snapshot again."
      else throwIO $ mkIOError doesNotExistErrorType "golden snapshot" Nothing (Just goldenSnapshotDir)
  readSnapshot goldenSnapshotDir `catch` \(err :: IOException) ->
    fail $ "Couldn't read the golden snapshot " ++ goldenSnapshotDir ++ ": " ++ show err

-- | Reads strictly, since a golden snapshot read may be followed by its update.
readSnapshot :: FilePath -> IO Snapshot
readSnapshot snapshotDir =
  getSnapshotFiles isContentCheckIgnored snapshotDir
    >>= mapM (\file -> (file,) <$> BS.readFile (snapshotDir </> file))

-- | Only writes the compared files, so ignored files (e.g. @node_modules@)
-- never end up in version control.
writeGoldenSnapshot :: Snapshot -> FilePath -> IO ()
writeGoldenSnapshot snapshot goldenSnapshotDir = do
  removePathForcibly goldenSnapshotDir
  forM_ snapshot $ \(file, content) -> do
    let goldenFile = goldenSnapshotDir </> file
    createDirectoryIfMissing True $ takeDirectory goldenFile
    BS.writeFile goldenFile content

-- | Reports all differences at once.
compareSnapshots :: Snapshot -> Snapshot -> IO (Maybe String)
compareSnapshots goldenSnapshot currentSnapshot =
  return $
    if null differences
      then Nothing
      else Just $ unlines $ "Current snapshot does not match the golden snapshot:" : differences
  where
    goldenFiles = map fst goldenSnapshot
    currentFiles = map fst currentSnapshot

    differences =
      concat
        [ map ("file missing in current snapshot: " ++) $ filter (`notElem` currentFiles) goldenFiles,
          map ("file not present in golden snapshot: " ++) $ filter (`notElem` goldenFiles) currentFiles,
          [ "file contents differ: " ++ file ++ "\n" ++ showContentDiff goldenContent currentContent
          | (file, goldenContent) <- goldenSnapshot,
            Just currentContent <- [lookup file currentSnapshot],
            goldenContent /= currentContent
          ]
        ]

showContentDiff :: BS.ByteString -> BS.ByteString -> String
showContentDiff goldenContent currentContent =
  case (TE.decodeUtf8' goldenContent, TE.decodeUtf8' currentContent) of
    (Right goldenText, Right currentText) ->
      truncateDiff $ "(< golden, > current)\n" ++ ppDiff (getGroupedDiff (textLines goldenText) (textLines currentText))
    _ -> "(binary files differ)"
  where
    textLines = map T.unpack . T.lines

    truncateDiff diff
      | length diff <= maxDiffLength = diff
      | otherwise = take maxDiffLength diff ++ "\n... (diff truncated)\n"

-- | How many characters of a file's diff a failure message shows, so that one
-- big diff doesn't bury the others. The files are in the snapshot dirs.
maxDiffLength :: Int
maxDiffLength = 10000

-- | Lists the files whose existence we check, so we notice when files appear
-- or disappear. That includes files whose content we don't compare.
writeManifest :: FilePath -> IO ()
writeManifest snapshotDir =
  getSnapshotFiles isExistenceCheckIgnored snapshotDir
    >>= writeFile (snapshotDir </> manifestFileName) . unlines

manifestFileName :: FilePath
manifestFileName = "snapshot-file-list.manifest"

isExistenceCheckIgnored :: FilePath -> Bool
isExistenceCheckIgnored =
  matchesAny $
    map isBasenameOf [".DS_Store", "node_modules"]
      ++ alwaysIgnoredPaths

isContentCheckIgnored :: FilePath -> Bool
isContentCheckIgnored =
  matchesAny $
    map
      isBasenameOf
      [ ".DS_Store",
        "CLAUDE.md",
        "node_modules",
        "dev.db",
        "dev.db-journal",
        ".gitignore",
        ".waspinfo",
        "package-lock.json",
        "tsconfig.wasp.tsbuildinfo",
        "tsconfig.src.tsbuildinfo",
        "dist"
      ]
      ++ [ isSubpathOf ".wasp/out/user" -- What `tsc` emits for the user's code. Like the SDK's `dist`, it's
         -- TypeScript's output, not Wasp's.
         ]
      ++ alwaysIgnoredPaths

alwaysIgnoredPaths :: [FilePath -> Bool]
alwaysIgnoredPaths =
  [ -- The @wasp/spec package copied into the project is identical to what we
    -- ship in waspc/data/packages/spec (built from packages/spec). It's only
    -- copied so `npm install` can reach it. If there are errors in this
    -- package, they will surface either during package tests or in the project
    -- snapshot.
    isSubpathOf . SP.fromRelDir $ getPackageInstallationPathInProject WaspSpecPackage,
    -- The project lock file persists by design and contains the PID of the
    -- last Wasp command, which is not deterministic.
    isSubpathOf $ SP.fromRelFile projectLockFileInWaspProjectDir,
    isExtensionOf ".tgz"
  ]

matchesAny :: [FilePath -> Bool] -> FilePath -> Bool
matchesAny predicates path = any ($ path) predicates

isBasenameOf :: FilePath -> FilePath -> Bool
isBasenameOf basename path = basename == takeFileName path

isSubpathOf :: FilePath -> FilePath -> Bool
isSubpathOf subPath path = splitDirectories subPath `isInfixOf` splitDirectories path

-- | Files (not directories) relative to the snapshot dir, sorted. The ignore
-- predicate also gets paths relative to the snapshot dir, so that it doesn't
-- match the dirs the snapshot dir is in.
getSnapshotFiles :: (FilePath -> Bool) -> FilePath -> IO [FilePath]
getSnapshotFiles isIgnored snapshotDir =
  sort . map (makeRelative snapshotDir)
    <$> (getDirFiltered (return . not . isIgnored . makeRelative snapshotDir) snapshotDir >>= filterM doesFileExist)

-- | Rewrites @package.json@ files in a deterministic format.
-- Ref: https://github.com/wasp-lang/wasp/issues/482
normalizePackageJsonFiles :: FilePath -> IO ()
normalizePackageJsonFiles snapshotDir =
  getSnapshotFiles isContentCheckIgnored snapshotDir
    >>= mapM_ (normalizePackageJson . (snapshotDir </>)) . filter ((== "package.json") . takeFileName)
  where
    normalizePackageJson file =
      BS.readFile file >>= \content -> case Aeson.eitherDecodeStrict content of
        Right json -> BSL.writeFile file $ formatJson json
        Left err -> fail $ "Couldn't parse " ++ file ++ ": " ++ err

    formatJson :: Aeson.Value -> BSL.ByteString
    formatJson =
      AesonPretty.encodePretty'
        AesonPretty.Config
          { AesonPretty.confIndent = AesonPretty.Spaces 2,
            AesonPretty.confCompare = compare,
            AesonPretty.confNumFormat = AesonPretty.Generic,
            AesonPretty.confTrailingNewline = True
          }
