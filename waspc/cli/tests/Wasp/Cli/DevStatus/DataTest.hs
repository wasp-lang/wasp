module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))
import Wasp.Project.RunConfig (ProjectRunConfig (..), makeLocalUrl)

spec_DevStatusData :: Spec
spec_DevStatusData = do
  describe "decodes what it encodes, for each server status" $
    mapM_
      ( \serverStatus -> it (show serverStatus) $ do
          let devStatus = recordServerStatus serverStatus $ makeInitialDevStatus 42
          Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
      )
      [ ServerRunning compileTime,
        ServerUpdating,
        ServerDown ServerCompilationFailed,
        ServerDown ServerBundlingFailed,
        ServerDown $ ServerProcessExited ExitSuccess,
        ServerDown $ ServerProcessExited $ ExitFailure 1
      ]
  describe "recordWatcherEvent" $ do
    it "transitions generatedApp across watcher events" $ do
      let upToDate = recordWatcherEvent WatchStarted $ makeInitialDevStatus 42
      upToDate.generatedApp `shouldBe` UpToDate

      let unchanged = recordWatcherEvent (FileChanged compileTime) upToDate
      unchanged.generatedApp `shouldBe` UpToDate

      let compiling = recordWatcherEvent RecompileTriggered unchanged
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordWatcherEvent (Compiled FailedCompile) compiling
      failed.generatedApp `shouldBe` CompilationFailed

      let compileChanges = CompileChanges compileTime [] []
          succeeded = recordWatcherEvent (Compiled $ SuccessfulCompile testRunConfig compileChanges) failed
      succeeded.generatedApp `shouldBe` UpToDate
      succeeded.lastSuccessfulCompileStartedAt `shouldBe` Just compileTime

  describe "isServerUpToDate" $ do
    it "is true for a running server before the first recompile" $
      isServerUpToDate (devStatusWith UpToDate Nothing $ ServerRunning compileTime) `shouldBe` True
    it "is true for a running server built for the latest compile" $
      isServerUpToDate (devStatusWith UpToDate (Just compileTime) $ ServerRunning compileTime) `shouldBe` True
    it "is false for a running server built for an older compile" $
      isServerUpToDate (devStatusWith UpToDate (Just laterCompileTime) $ ServerRunning compileTime) `shouldBe` False
    it "is false while the generated app isn't up to date" $
      isServerUpToDate (devStatusWith Compiling Nothing $ ServerRunning compileTime) `shouldBe` False
    it "is false while the server is updating" $
      isServerUpToDate (devStatusWith UpToDate Nothing ServerUpdating) `shouldBe` False
  where
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith generatedApp lastSuccessfulCompileStartedAt serverStatus =
      recordServerStatus serverStatus (makeInitialDevStatus 42) {generatedApp, lastSuccessfulCompileStartedAt}
    testRunConfig =
      ProjectRunConfig
        { clientUrl = makeLocalUrl 3000 Nothing,
          serverUrl = makeLocalUrl 3001 Nothing,
          clientPort = 3000,
          serverPort = 3001,
          databaseUrl = Nothing
        }
