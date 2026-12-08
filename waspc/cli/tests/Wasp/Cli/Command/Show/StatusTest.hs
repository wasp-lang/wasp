module Wasp.Cli.Command.Show.StatusTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordDevUrls)
import Wasp.Cli.DevStatus.Urls (DevUrls (..))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  it "encodes StatusReport to the JSON that `wasp show status --json` prints" $ do
    let devStatus = recordDevUrls devUrls $ makeInitialDevStatus 42
    Aeson.decode "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"Compiling\"}"
      `shouldBe` Just (Aeson.toJSON $ StatusReport devStatus)
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
