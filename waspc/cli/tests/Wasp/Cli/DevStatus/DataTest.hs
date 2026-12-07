module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Network.URI (parseURI)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

spec_DevStatusData :: Spec
spec_DevStatusData = do
  it "encodes StatusReport to the JSON that `wasp show status --json` prints" $ do
    let devStatus =
          recordServerStatus (ServerRunning compileTime)
            $ recordWatcherEvent WatchStarted
            $ recordDevUrls devUrls
            $ makeInitialDevStatus 42
    Aeson.decode
      "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"UpToDate\",\
      \\"server\":{\"status\":\"Running\",\"upToDate\":true}}"
      `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

  describe "decodes what it encodes, for each server status" $
    mapM_
      ( \serverStatus -> it (show serverStatus) $ do
          let devStatus = recordServerStatus serverStatus $ makeInitialDevStatus 42
          Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
      )
      [ ServerRunning compileTime,
        ServerUpdating,
        ServerDown CompileFailed,
        ServerDown BundleFailed,
        ServerDown $ ProcessExited ExitSuccess,
        ServerDown $ ProcessExited $ ExitFailure 1
      ]

  describe "recordWatcherEvent" $ do
    it "transitions generatedApp across watcher events" $ do
      let upToDate = recordWatcherEvent WatchStarted $ makeInitialDevStatus 42
      upToDate.generatedApp `shouldBe` UpToDate

      let unchanged = recordWatcherEvent (FileChanged compileTime) upToDate
      unchanged.generatedApp `shouldBe` UpToDate

      let compiling = recordWatcherEvent ChangeDetected unchanged
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordWatcherEvent (Compiled FailedCompile) compiling
      failed.generatedApp `shouldBe` CompilationFailed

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
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith generatedApp lastSuccessfulCompileStartedAt serverStatus =
      recordServerStatus serverStatus (makeInitialDevStatus 42) {generatedApp, lastSuccessfulCompileStartedAt}
