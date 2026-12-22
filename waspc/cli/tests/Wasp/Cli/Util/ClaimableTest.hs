module Wasp.Cli.Util.ClaimableTest where

import Data.Char (toUpper)
import Test.Hspec
import Wasp.Cli.Util.Claimable (Claimable (..), claim, latest)

spec_Claimable :: Spec
spec_Claimable = do
  describe "claim" $ do
    it "returns Just and transitions Unclaimed to Claimed" $
      claim (Unclaimed val) `shouldBe` (Just val, Claimed val)

    it "returns Nothing and keeps Claimed unchanged" $
      claim (Claimed val) `shouldBe` (Nothing, Claimed val)

  describe "latest" $ do
    it "returns the value for both Unclaimed and Claimed" $ do
      latest (Unclaimed val) `shouldBe` val
      latest (Claimed val) `shouldBe` val

  describe "Functor" $ do
    it "maps the inner value while preserving Claimed and Unclaimed" $ do
      fmap (map toUpper) (Unclaimed val) `shouldBe` Unclaimed "HELLO"
      fmap (map toUpper) (Claimed val) `shouldBe` Claimed "HELLO"
  where
    val = "hello" :: String
