module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.DevStatus.Data

spec_DevStatusData :: Spec
spec_DevStatusData = do
  it "encodes to the JSON that `wasp show status --json` prints" $ do
    Aeson.decode "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"Compiling\"}"
      `shouldBe` Just (Aeson.toJSON devStatus)
  where
    devStatus = recordDevUrls devUrls $ makeInitialDevStatus 42
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
