module Wasp.Cli.DevStatus.DataTest where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

spec_DevStatusData :: Spec
spec_DevStatusData = do
  describe "recordWatcherEvent" $ do
    it "transitions generatedApp across watcher events" $ do
      let upToDate = recordWatcherEvent WatchStarted $ makeInitialDevStatus 42
      upToDate.generatedApp `shouldBe` UpToDate

      let unchanged = recordWatcherEvent (FileChanged someTime) upToDate
      unchanged.generatedApp `shouldBe` UpToDate

      let compiling = recordWatcherEvent RecompileTriggered unchanged
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordWatcherEvent (Compiled FailedCompile) compiling
      failed.generatedApp `shouldBe` CompilationFailed
  where
    someTime = UTCTime (fromGregorian 2026 12 7) (secondsToDiffTime 0)
