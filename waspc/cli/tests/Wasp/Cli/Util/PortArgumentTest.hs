module Wasp.Cli.Util.PortArgumentTest where

import Data.Bifunctor (first)
import Test.Hspec
import Wasp.Cli.Util.PortArgument (parsePort)
import Wasp.Util.TextStyle (stripStyles)

spec_parsePort :: Spec
spec_parsePort = do
  describe "parsePort" $ do
    it "accepts a port number" $ do
      parsePort "3000" `shouldBe` Right 3000

    it "rejects 0, which would let the OS pick a port" $ do
      first stripStyles (parsePort "0") `shouldBe` Left "0 is not a valid port"

    it "shows an input that isn't a port in quotes" $ do
      first stripStyles (parsePort "80a") `shouldBe` Left "\"80a\" is not a valid port"

    it "says in words that the input is empty" $ do
      first stripStyles (parsePort "") `shouldBe` Left "the port can't be empty, it must be between 1 and 65535"
      first stripStyles (parsePort "  ") `shouldBe` Left "the port can't be empty, it must be between 1 and 65535"
