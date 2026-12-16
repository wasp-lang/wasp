module Util.Network.URITest where

import Test.Hspec
import Wasp.Util.Network.URI (escapeUriPath)

spec_escapeUriPath :: Spec
spec_escapeUriPath =
  describe "escapeUriPath" $ do
    it "keeps plain paths and valid path characters unescaped" $ do
      escapeUriPath "/app/" `shouldBe` "/app/"
      escapeUriPath "/@org/v1+beta:latest/" `shouldBe` "/@org/v1+beta:latest/"

    it "percent-encodes spaces, percent signs, and query/fragment delimiters" $ do
      escapeUriPath "/my preview/" `shouldBe` "/my%20preview/"
      escapeUriPath "/a?b#c%d/" `shouldBe` "/a%3Fb%23c%25d/"
