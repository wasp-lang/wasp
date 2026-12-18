module Util.TextStyleTest where

import Test.Hspec
import Test.Tasty.QuickCheck (arbitrary, elements, forAll, listOf, property, suchThat, (===))
import Wasp.Util.TextStyle (Style (..), applyStyles, stripStyles, styleCode, styleTitle)

spec_stripStyles :: Spec
spec_stripStyles = do
  describe "stripStyles" $ do
    it "leaves a text without styles as it is" $ do
      stripStyles "Run wasp install" `shouldBe` "Run wasp install"

    it "removes the styles that this module's functions add" $ do
      stripStyles ("Run " ++ styleCode "wasp install") `shouldBe` "Run wasp install"
      stripStyles (styleTitle "Checking your environment") `shouldBe` "Checking your environment"
      stripStyles (applyStyles [Red] "Something went wrong") `shouldBe` "Something went wrong"

    it "removes several styles on one text, and styles on several parts of a text" $ do
      stripStyles (applyStyles [Bold, Yellow, Underline] "wasp dev") `shouldBe` "wasp dev"
      stripStyles (applyStyles [Green] "Docs:" ++ " " ++ applyStyles [Cyan] "https://wasp.sh/docs")
        `shouldBe` "Docs: https://wasp.sh/docs"

    it "removes a style inside of another style" $ do
      stripStyles (applyStyles [Red] ("Run " ++ styleCode "wasp install" ++ " first")) `shouldBe` "Run wasp install first"

    it "gives back the text that was styled, whatever the text and the styles" $
      property $
        forAll (listOf $ elements someStyles) $ \styles ->
          forAll textWithoutEscapeCharacter $ \text ->
            stripStyles (applyStyles styles text) === text

    it "removes the codes that other programs write, e.g. colours with several parameters" $ do
      stripStyles "\ESC[38;5;196mERROR\ESC[0m in main.wasp.ts" `shouldBe` "ERROR in main.wasp.ts"

    it "keeps brackets and letters that only look like a part of a code" $ do
      stripStyles "See [1] and items[0m]" `shouldBe` "See [1] and items[0m]"

    it "keeps an escape character that doesn't start a code" $ do
      stripStyles "before\ESCafter" `shouldBe` "before\ESCafter"

    it "drops a code that is cut off at the end of the text, and keeps the text before it" $ do
      stripStyles "Compiling\ESC[3" `shouldBe` "Compiling"
      stripStyles "Compiling\ESC[" `shouldBe` "Compiling"
  where
    someStyles = [Red, Green, Yellow, Blue, Magenta, Cyan, Grey, RedBg, Bold, Underline]
    textWithoutEscapeCharacter = listOf $ arbitrary `suchThat` (/= '\ESC')
