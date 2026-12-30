module Wasp.Cli.Util.HttpUrlArgumentTest where

import Data.Bifunctor (first)
import Data.Either (isLeft)
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.Util.HttpUrlArgument (parseHttpUrl)
import Wasp.Util.TextStyle (stripStyles)

spec_parseHttpUrl :: Spec
spec_parseHttpUrl = do
  describe "parseHttpUrl" $ do
    it "accepts http and https URLs with a host" $ do
      parseHttpUrl "http://192.168.1.39.nip.io:3000" `shouldBe` Right (fromJust $ parseURI "http://192.168.1.39.nip.io:3000")
      parseHttpUrl "https://my-app.loca.lt" `shouldBe` Right (fromJust $ parseURI "https://my-app.loca.lt")

    it "accepts URLs with a path" $ do
      parseHttpUrl "http://192.168.1.39.nip.io:3000/app/" `shouldBe` Right (fromJust $ parseURI "http://192.168.1.39.nip.io:3000/app/")

    it "rejects ports outside of 1-65535" $ do
      parseHttpUrl "http://example.com:0" `shouldSatisfy` isLeft
      parseHttpUrl "http://example.com:65536" `shouldSatisfy` isLeft
      parseHttpUrl "http://example.com:99999999999" `shouldSatisfy` isLeft

    it "rejects relative URLs" $ do
      parseHttpUrl "localhost:3000" `shouldSatisfy` isLeft
      parseHttpUrl "/app" `shouldSatisfy` isLeft

    it "rejects schemes other than http and https" $ do
      parseHttpUrl "ftp://example.com" `shouldSatisfy` isLeft

    it "rejects URLs without a host" $ do
      parseHttpUrl "http://" `shouldSatisfy` isLeft
      parseHttpUrl "http:///path" `shouldSatisfy` isLeft

    it "rejects URLs with a query or a fragment" $ do
      parseHttpUrl "https://example.com?x=1" `shouldSatisfy` isLeft
      parseHttpUrl "https://example.com#top" `shouldSatisfy` isLeft

    it "shows the input in quotes" $ do
      first stripStyles (parseHttpUrl "localhost") `shouldBe` Left "\"localhost\" is not a valid absolute URL"

    it "says in words that the input is empty" $ do
      first stripStyles (parseHttpUrl "") `shouldBe` Left "the URL can't be empty, it must start with \"http://\" or \"https://\""
      first stripStyles (parseHttpUrl "  ") `shouldBe` Left "the URL can't be empty, it must start with \"http://\" or \"https://\""
