module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.DevStatus.Data

spec_DevStatusData :: Spec
spec_DevStatusData = do
  describe "JSON" $ do
    it "has null URLs until they are known" $ do
      Aeson.decode "{\"pid\":42,\"urls\":null,\"compiler\":\"Compiling\"}"
        `shouldBe` Just (Aeson.toJSON initialDevStatus)

    it "has URLs as strings" $ do
      Aeson.decode "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"compiler\":\"Compiling\"}"
        `shouldBe` Just (Aeson.toJSON devStatusWithUrls)

    it "round-trips a dev status" $ do
      Aeson.decode (Aeson.encode devStatusWithUrls) `shouldBe` Just devStatusWithUrls

    it "rejects invalid URLs" $ do
      (Aeson.decode "{\"client\":\"not a url\",\"server\":\"http://localhost:3001\"}" :: Maybe DevUrls) `shouldBe` Nothing
  where
    initialDevStatus = makeInitialDevStatus 42
    devStatusWithUrls = recordDevUrls devUrls initialDevStatus
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
