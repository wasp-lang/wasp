module Wasp.Cli.Command.Show.StatusTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordDevUrls, recordGeneratedAppStatus, recordServerStatus)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  describe "StatusReport JSON encoding" $ do
    it "encodes a running server" $ do
      let devStatus =
            recordServerStatus (ServerRunning compileTime)
              $ recordGeneratedAppStatus UpToDate
              $ recordDevUrls devUrls
              $ makeInitialDevStatus 42
      Aeson.decode
        "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"UpToDate\",\
        \\"server\":{\"status\":\"Running\",\"upToDate\":true}}"
        `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

    it "encodes an updating server" $ do
      let devStatus =
            recordServerStatus ServerUpdating
              $ recordGeneratedAppStatus UpToDate
              $ makeInitialDevStatus 42
      Aeson.decode
        "{\"pid\":42,\"urls\":null,\"generatedApp\":\"UpToDate\",\
        \\"server\":{\"status\":\"Updating\",\"upToDate\":false}}"
        `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

    describe "encodes a down server for each reason" $
      mapM_
        ( \(downReason, expectedServerJson) -> it (show downReason) $ do
            let devStatus =
                  recordServerStatus (ServerDown downReason)
                    $ recordGeneratedAppStatus UpToDate
                    $ makeInitialDevStatus 42
            Aeson.decode
              ( "{\"pid\":42,\"urls\":null,\"generatedApp\":\"UpToDate\",\"server\":"
                  <> expectedServerJson
                  <> "}"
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
