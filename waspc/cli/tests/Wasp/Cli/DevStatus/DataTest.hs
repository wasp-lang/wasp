module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Network.URI (parseURI)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..))
import qualified Wasp.Generator.ServerGenerator.ServerStatus as ServerStatus
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

spec_DevStatusData :: Spec
spec_DevStatusData = do
  it "encodes to the JSON that `wasp show status --json` prints" $ do
    let devStatus =
          toDevStatus
            $ recordServerStatus (ServerStatus.ServerRunning compileTime)
            $ recordWatcherEvent WatchStarted
            $ recordDevUrls devUrls
            $ makeInitialDevStatusState 42
    Aeson.decode
      "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"UpToDate\",\
      \\"server\":{\"status\":\"Running\",\"upToDate\":true}}"
      `shouldBe` Just (Aeson.toJSON devStatus)

  describe "decodes what it encodes, for each server status" $
    mapM_
      ( \serverStatus -> it (show serverStatus) $ do
          let devStatus = toDevStatus $ recordServerStatus serverStatus $ makeInitialDevStatusState 42
          Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
      )
      [ ServerStatus.ServerRunning compileTime,
        ServerStatus.ServerUpdating,
        ServerStatus.ServerDown CompileFailed,
        ServerStatus.ServerDown BundleFailed,
        ServerStatus.ServerDown $ ProcessExited ExitSuccess,
        ServerStatus.ServerDown $ ProcessExited $ ExitFailure 1
      ]

  describe "recordWatcherEvent" $ do
    it "transitions generatedApp across watcher events" $ do
      let upToDate = recordWatcherEvent WatchStarted $ makeInitialDevStatusState 42
      upToDate.sessionGeneratedApp `shouldBe` UpToDate

      let unchanged = recordWatcherEvent (FileChanged compileTime) upToDate
      unchanged.sessionGeneratedApp `shouldBe` UpToDate

      let compiling = recordWatcherEvent ChangeDetected unchanged
      compiling.sessionGeneratedApp `shouldBe` Compiling

      let failed = recordWatcherEvent (Compiled FailedCompile) compiling
      failed.sessionGeneratedApp `shouldBe` CompilationFailed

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
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith sessionGeneratedApp lastSuccessfulCompileStartedAt serverStatus =
      toDevStatus $ recordServerStatus serverStatus (makeInitialDevStatusState 42) {sessionGeneratedApp, lastSuccessfulCompileStartedAt}
