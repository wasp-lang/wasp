module Wasp.Cli.Util.ParserTest where

import Test.Hspec
import Wasp.Cli.Util.Parser (parseNonBlank)

spec_parseNonBlank :: Spec
spec_parseNonBlank = do
  describe "parseNonBlank" $ do
    it "accepts an argument that has something in it" $ do
      parseNonBlank "the migration name" "add users" `shouldBe` Right "add users"

    it "says in words that the argument is empty" $ do
      parseNonBlank "the migration name" "" `shouldBe` Left "the migration name can't be empty"
      parseNonBlank "the migration name" "  " `shouldBe` Left "the migration name can't be empty"
