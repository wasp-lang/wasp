module Wasp.Cli.Command.Show.StatusTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordDevUrls, recordServerStatus, recordWatcherEvent)
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus (..))

spec_ShowStatus :: Spec
spec_ShowStatus = do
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
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
