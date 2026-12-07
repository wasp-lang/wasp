module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Cli.WatcherEvent (WatcherEvent (..))
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

spec_DevStatusData :: Spec
spec_DevStatusData = do
  it "encodes StatusReport to the JSON that `wasp show status --json` prints" $ do
    Aeson.decode "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"Compiling\"}"
      `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)

  it "decodes what it encodes" $
    Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

  describe "recordWatcherEvent" $ do
    it "transitions generatedApp across watcher events" $ do
      let upToDate = recordWatcherEvent WatchStarted initial
      upToDate.generatedApp `shouldBe` UpToDate

      let unchanged = recordWatcherEvent (FileChanged someTime) upToDate
      unchanged.generatedApp `shouldBe` UpToDate

      let compiling = recordWatcherEvent ChangeDetected unchanged
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordWatcherEvent (Compiled FailedCompile) compiling
      failed.generatedApp `shouldBe` CompilationFailed
  where
    initial = makeInitialDevStatus 42
    devStatus = recordDevUrls devUrls initial
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    someTime = UTCTime (fromGregorian 2026 12 7) (secondsToDiffTime 0)
