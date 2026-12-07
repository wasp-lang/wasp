module Wasp.Cli.DevStatus.SessionTest where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Test.Hspec
import Wasp.Cli.DevStatus.Data (DevServerStatus (..), DevStatus (server))
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Session
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import qualified Wasp.Generator.ServerGenerator.ServerStatus as ServerStatus
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

spec_DevStatusSession :: Spec
spec_DevStatusSession = do
  describe "recordWatcherEvent" $ do
    it "transitions generatedApp across watcher events" $ do
      let upToDate = recordWatcherEvent WatchStarted $ makeInitialDevSession 42
      upToDate.generatedApp `shouldBe` UpToDate

      let unchanged = recordWatcherEvent (FileChanged compileTime) upToDate
      unchanged.generatedApp `shouldBe` UpToDate

      let compiling = recordWatcherEvent ChangeDetected unchanged
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordWatcherEvent (Compiled FailedCompile) compiling
      failed.generatedApp `shouldBe` CompilationFailed

  describe "server.upToDate" $ do
    it "is true for a running server before the first recompile" $
      (devStatusWith UpToDate Nothing $ ServerStatus.ServerRunning compileTime).server.upToDate `shouldBe` True
    it "is true for a running server built for the latest compile" $
      (devStatusWith UpToDate (Just compileTime) $ ServerStatus.ServerRunning compileTime).server.upToDate `shouldBe` True
    it "is false for a running server built for an older compile" $
      (devStatusWith UpToDate (Just laterCompileTime) $ ServerStatus.ServerRunning compileTime).server.upToDate `shouldBe` False
    it "is false while the generated app isn't up to date" $
      (devStatusWith Compiling Nothing $ ServerStatus.ServerRunning compileTime).server.upToDate `shouldBe` False
    it "is false while the server is updating" $
      (devStatusWith UpToDate Nothing ServerStatus.ServerUpdating).server.upToDate `shouldBe` False
  where
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith generatedApp lastSuccessfulCompileStartedAt serverStatus =
      toDevStatus $ recordServerStatus serverStatus (makeInitialDevSession 42) {generatedApp, lastSuccessfulCompileStartedAt}
