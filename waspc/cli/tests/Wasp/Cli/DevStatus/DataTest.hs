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
import qualified Wasp.Cli.WatcherEvent as WatcherEvent
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..))
import Wasp.Project.RunConfig (ProjectRunConfig (..), makeLocalUrl)

spec_DevStatusData :: Spec
spec_DevStatusData = do
  it "encodes StatusReport to the JSON that `wasp show status --json` prints" $ do
    let devStatus =
          recordDbMigrationStatus DbUpToDate
            $ recordServerStatus (ServerRunning compileTime)
            $ recordWatcherEvent WatcherEvent.WatchStarted
            $ recordDevUrls devUrls
            $ makeInitialDevStatus 42
    Aeson.decode
      "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"UpToDate\",\
      \\"server\":{\"status\":\"Running\",\"upToDate\":true},\"database\":{\"status\":\"UpToDate\"}}"
      `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

  it "encodes database as null before the initial check completes" $ do
    let devStatus = makeInitialDevStatus 42
    Aeson.decode
      "{\"pid\":42,\"urls\":null,\"generatedApp\":\"Compiling\",\
      \\"server\":{\"status\":\"Updating\",\"upToDate\":false},\"database\":null}"
      `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

  it "encodes database NeedsMigration reason in StatusReport JSON" $ do
    let devStatus =
          recordDbMigrationStatus (DbNeedsMigration SchemaChanged)
            $ recordServerStatus (ServerRunning compileTime)
            $ recordWatcherEvent WatcherEvent.WatchStarted
            $ makeInitialDevStatus 42
    Aeson.decode
      "{\"pid\":42,\"urls\":null,\"generatedApp\":\"UpToDate\",\
      \\"server\":{\"status\":\"Running\",\"upToDate\":true},\"database\":{\"status\":\"NeedsMigration\",\"reason\":\"SchemaChanged\"}}"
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
      let upToDate = recordWatcherEvent WatcherEvent.WatchStarted $ makeInitialDevStatus 42
      upToDate.generatedApp `shouldBe` UpToDate

      let unchanged = recordWatcherEvent (WatcherEvent.FileChanged compileTime) upToDate
      unchanged.generatedApp `shouldBe` UpToDate

      let compiling = recordWatcherEvent WatcherEvent.ChangeDetected unchanged
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordWatcherEvent WatcherEvent.CompileFailed compiling
      failed.generatedApp `shouldBe` CompilationFailed

    it "updates generatedApp, compile timestamp, and database atomically on CompileSucceeded" $ do
      let compileChanges = CompileChanges compileTime [] []
          updated =
            recordWatcherEvent (WatcherEvent.CompileSucceeded dummyRunConfig compileChanges $ DbNeedsMigration SchemaChanged) $
              makeInitialDevStatus 42
      updated.generatedApp `shouldBe` UpToDate
      updated.lastSuccessfulCompileStartedAt `shouldBe` Just compileTime
      updated.database `shouldBe` Just (DbNeedsMigration SchemaChanged)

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
    dummyRunConfig =
      ProjectRunConfig
        { clientUrl = makeLocalUrl 3000 Nothing,
          serverUrl = makeLocalUrl 3001 Nothing,
          clientPort = 3000,
          serverPort = 3001,
          databaseUrl = Nothing
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith generatedApp lastSuccessfulCompileStartedAt serverStatus =
      recordServerStatus serverStatus (makeInitialDevStatus 42) {generatedApp, lastSuccessfulCompileStartedAt}
