import Control.Concurrent (getNumCapabilities)
{- HLINT ignore "Avoid restricted function" -}

import FileSystem (devWaspNpmPackagesDirInWaspcDir, getWaspcDirPath, waspCliDevToolInWaspcDir)
import SnapshotTest (testTreeFromSnapshotTest)
import StrongPath ((</>))
import StrongPath qualified as SP
import System.Environment (lookupEnv, setEnv)
import System.FilePath (dropTrailingPathSeparator)
import System.Info (os)
import System.Process (callCommand)
import Test (testTreeFromTest)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Tests.IncrementalTypeCheckingTest (incrementalTypeCheckingTest)
import Tests.SdkPackageExportsTest (makeSdkPackageExportsTestTree)
import Tests.ServerTypeCheckingTest (serverTypeCheckingTest)
import Tests.SnapshotTests.KitchenSinkSnapshotTest (kitchenSinkSnapshotTest)
import Tests.SnapshotTests.WaspBuildSnapshotTest (waspBuildSnapshotTest)
import Tests.SnapshotTests.WaspCompileSnapshotTest (waspCompileSnapshotTest)
import Tests.SnapshotTests.WaspMcpSnapshotTest (waspMcpSnapshotTest)
import Tests.SnapshotTests.WaspMigrateSnapshotTest (waspMigrateSnapshotTest)
import Tests.SnapshotTests.WaspNewSnapshotTest (waspNewSnapshotTest)
import Tests.ViteBuildTest (viteBuildTest)
import Tests.ViteConfigTest (viteConfigTest)
import Tests.VitestTest (vitestTest)
import Tests.WaspBuildTest (waspBuildTest)
import Tests.WaspCleanTest (waspCleanTest)
import Tests.WaspCompileTest (waspCompileTest)
import Tests.WaspCompletionTest (waspCompletionTest)
import Tests.WaspDbMigrateDevTest (waspDbMigrateDevTest)
import Tests.WaspDbResetTest (waspDbResetTest)
import Tests.WaspDbSeedTest (waspDbSeedTest)
import Tests.WaspDbStartTest (waspDbStartTest)
import Tests.WaspDevTest (waspDevTest)
import Tests.WaspDockerfileTest (waspDockerfileTest)
import Tests.WaspNewTest (waspNewTest)
import Tests.WaspNpmPackageAvailableTest (waspNpmPackageAvailableTest)
import Tests.WaspProjectLockTest (waspProjectLockTest)
import Tests.WaspShowTest (waspShowTest)
import Tests.WaspSpecEntityTypesTest (waspSpecEntityTypesTest)
import Tests.WaspTelemetryTest (waspTelemetryTest)
import Tests.WaspTsSpecNodeEnvTest (waspTsSpecNodeEnvTest)
import Tests.WaspVersionTest (waspVersionTest)
import Text.Read (readMaybe)
import UnliftIO.Async (pooledMapConcurrentlyN)
import Wasp.Cli.DevWaspNpmPackages (devWaspNpmPackagesDirEnvVarName)

main :: IO ()
main = do
  if os == "mingw32"
    then putStrLn "Skipping end-to-end tests on Windows due to tests using *nix-only commands"
    else do
      ensureE2eTestsEnvironment
      warmUpWaspCli
      e2eTests >>= defaultMain

ensureE2eTestsEnvironment :: IO ()
ensureE2eTestsEnvironment = do
  waspcDir <- getWaspcDirPath
  -- Runs the tests using the current state of the `waspc` project.
  setEnvIfUnset "WASP_CLI_CMD" $ SP.fromAbsFile (waspcDir </> waspCliDevToolInWaspcDir)
  -- The test projects depend on the dev Wasp npm packages of this repo, no
  -- matter which Wasp CLI runs the tests.
  setEnvIfUnset devWaspNpmPackagesDirEnvVarName $ dropTrailingPathSeparator $ SP.fromAbsDir (waspcDir </> devWaspNpmPackagesDirInWaspcDir)
  where
    setEnvIfUnset :: String -> String -> IO ()
    setEnvIfUnset name value = lookupEnv name >>= maybe (setEnv name value) (const $ return ())

-- | Builds the dev Wasp CLI once, serially, before the snapshot tests start
-- invoking it concurrently (via 'pooledMapConcurrentlyN' in 'e2eTests').
--
-- The dev CLI runs through `cabal run`, and Cabal does not support several
-- concurrent invocations sharing a single `dist-newstyle`: if the first build
-- isn't finished, the parallel invocations race to register the inplace package
-- and fail with "package.conf.inplace already exists". Doing one serial
-- invocation here forces that build to complete first, so the concurrent
-- invocations only ever run the already-built CLI.
warmUpWaspCli :: IO ()
warmUpWaspCli = callCommand "$WASP_CLI_CMD version >/dev/null 2>&1" -- We don't need any output.

-- TODO: Investigate automatically discovering the tests.
-- TODO: Refactor tests DSL so it does not depend on bash commands. Use pure Haskell instead.
--       See: github.com/wasp-lang/wasp/issues/3404
e2eTests :: IO TestTree
e2eTests = do
  maxConcurrentSnapshotBuilds <- getMaxConcurrentSnapshotBuilds
  putStrLn $ "Preparing snapshot tests with up to " ++ show maxConcurrentSnapshotBuilds ++ " concurrent build(s). Override with WASP_E2E_TEST_MAX_JOBS."
  snapshotTestTrees <-
    pooledMapConcurrentlyN
      maxConcurrentSnapshotBuilds
      testTreeFromSnapshotTest
      [ waspNewSnapshotTest,
        waspCompileSnapshotTest,
        waspBuildSnapshotTest,
        waspMigrateSnapshotTest,
        waspMcpSnapshotTest,
        kitchenSinkSnapshotTest
      ]
  shellTestTrees <-
    mapM
      testTreeFromTest
      [ -- general Wasp commads
        waspNewTest,
        waspTelemetryTest,
        waspCompletionTest,
        waspVersionTest,
        -- Wasp project commands
        waspCompileTest,
        waspDevTest,
        -- NOTE(Franjo): The following tests have the `FIXME` comment because they
        -- are long running processes, which we haven't implmemented support for yet.
        -- These will be fixed as part of the refactor to pure Haskell tests.
        waspBuildTest,
        waspTsSpecNodeEnvTest,
        viteBuildTest,
        viteConfigTest,
        vitestTest,
        -- FIXME: waspBuildStartTest,
        waspCleanTest,
        waspProjectLockTest,
        waspNpmPackageAvailableTest,
        waspShowTest,
        waspDockerfileTest,
        -- FIXME: waspStudioTest,
        -- Wasp project db commands
        waspDbStartTest,
        -- FIXME: waspDbStudioTest,
        waspDbSeedTest,
        waspDbResetTest,
        waspDbMigrateDevTest,
        waspSpecEntityTypesTest,
        incrementalTypeCheckingTest,
        serverTypeCheckingTest
      ]
  sdkPackageExportsTestTree <- makeSdkPackageExportsTestTree

  return $
    testGroup
      "E2E tests"
      [ testGroup "Snapshot Tests" snapshotTestTrees,
        testGroup "Shell tests" shellTestTrees,
        testGroup "Tests" [sdkPackageExportsTestTree]
      ]

-- | How many snapshot tests we prepare concurrently.
--
-- Each snapshot test shells out to Node tooling (`npm install`, `tsc`,
-- `vite build`, ...) that already parallelizes across every core, so preparing
-- all of them at once oversubscribes the CPU. We therefore cap the fan-out.
--
-- The default scales with the number of available cores (a fraction of them,
-- since each build is itself multi-core). Set @WASP_E2E_TEST_MAX_JOBS@ to a
-- positive integer to override it (e.g. @1@ for fully serial preparation).
getMaxConcurrentSnapshotBuilds :: IO Int
getMaxConcurrentSnapshotBuilds = do
  numCores <- getNumCapabilities
  override <- (>>= readMaybe) <$> lookupEnv "WASP_E2E_TEST_MAX_JOBS"
  return $ case override of
    Just n | n >= 1 -> n
    _ -> max 1 (numCores `div` 4)
