module Wasp.Cli.Command.Show.StatusTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordDbMigrationStatus, recordDevUrls, recordServerStatus, recordWatcherEvent)
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import qualified Wasp.Cli.WatcherEvent as WatcherEvent
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  describe "StatusReport JSON encoding" $ do
    it "encodes a running server and up-to-date database" $ do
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

    it "encodes database NeedsMigration reason" $ do
      let devStatus =
            recordDbMigrationStatus (DbNeedsMigration SchemaChanged)
              $ recordServerStatus (ServerRunning compileTime)
              $ recordWatcherEvent WatcherEvent.WatchStarted
              $ makeInitialDevStatus 42
      Aeson.decode
        "{\"pid\":42,\"urls\":null,\"generatedApp\":\"UpToDate\",\
        \\"server\":{\"status\":\"Running\",\"upToDate\":true},\"database\":{\"status\":\"NeedsMigration\",\"reason\":\"SchemaChanged\"}}"
        `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

    it "encodes database CheckFailed" $ do
      let devStatus =
            recordDbMigrationStatus DbMigrationCheckFailed
              $ recordServerStatus (ServerRunning compileTime)
              $ recordWatcherEvent WatcherEvent.WatchStarted
              $ makeInitialDevStatus 42
      Aeson.decode
        "{\"pid\":42,\"urls\":null,\"generatedApp\":\"UpToDate\",\
        \\"server\":{\"status\":\"Running\",\"upToDate\":true},\"database\":{\"status\":\"CheckFailed\"}}"
        `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

    describe "encodes a down server for each reason" $
      mapM_
        ( \(downReason, expectedServerJson) -> it (show downReason) $ do
            let devStatus =
                  recordServerStatus (ServerDown downReason)
                    $ recordWatcherEvent WatcherEvent.WatchStarted
                    $ makeInitialDevStatus 42
            Aeson.decode
              ( "{\"pid\":42,\"urls\":null,\"generatedApp\":\"UpToDate\",\"server\":"
                  <> expectedServerJson
                  <> ",\"database\":null}"
              )
              `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)
        )
        [ (ServerCompilationFailed, "{\"status\":\"Down\",\"reason\":\"CompilationFailed\",\"upToDate\":false}"),
          (ServerBundlingFailed, "{\"status\":\"Down\",\"reason\":\"BundlingFailed\",\"upToDate\":false}"),
          (ServerProcessExited ExitSuccess, "{\"status\":\"Down\",\"reason\":\"ProcessExited\",\"exitCode\":0,\"upToDate\":false}"),
          (ServerProcessExited (ExitFailure 1), "{\"status\":\"Down\",\"reason\":\"ProcessExited\",\"exitCode\":1,\"upToDate\":false}")
        ]
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
