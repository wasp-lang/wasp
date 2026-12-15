{-# OPTIONS_GHC -fno-warn-orphans #-}

module Psl.Generator.ModelTest where

import Psl.Common.ModelTest (sampleBodyAst)
import Test.Hspec
import Text.Megaparsec qualified as Megaparsec
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Psl.Ast.Schema qualified as Psl.Schema
import Wasp.Psl.Generator.Schema (generateSchemaBlock)
import Wasp.Psl.Parser.Model qualified as Psl.Parser.Model

spec_generatePslModel :: Spec
spec_generatePslModel = do
  describe "Complex example" $ do
    let pslModelAst = Psl.Model.Model "User" sampleBodyAst

    it "parse(generate(sampleBodyAst)) == sampleBodyAst" $ do
      Megaparsec.parse Psl.Parser.Model.model "" (generateSchemaBlock $ Psl.Schema.ModelBlock pslModelAst) `shouldBe` Right pslModelAst
