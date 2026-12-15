module Psl.Parser.EnumTest where

import Data.Text qualified as T
import NeatInterpolation (trimming)
import Test.Hspec
import Text.Megaparsec qualified as Megaparsec
import Wasp.Psl.Ast.Argument qualified as Psl.Argument
import Wasp.Psl.Ast.Attribute qualified as Psl.Attribute
import Wasp.Psl.Ast.Enum qualified as Psl.Enum
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.Psl.Parser.Enum qualified as Psl.Parser

spec_parsePslEnum :: Spec
spec_parsePslEnum = do
  describe "Enum parsing" $ do
    it "Basic example" $ do
      let source =
            T.unpack
              [trimming|
                enum Role {
                  USER // inline comments
                  ADMIN @map("ADMIN_MAPPING")

                  @@map("enum_name")
                }
              |]
          expectedAst =
            Psl.Enum.Enum
              "Role"
              $ Psl.WithCtx.empty
                <$> [ Psl.Enum.ElementValue "USER" [],
                      Psl.Enum.ElementValue
                        "ADMIN"
                        [ Psl.Attribute.Attribute
                            "map"
                            [Psl.Argument.ArgUnnamed $ Psl.Argument.StringExpr "ADMIN_MAPPING"]
                        ],
                      Psl.Enum.ElementBlockAttribute $
                        Psl.Attribute.Attribute
                          "map"
                          [Psl.Argument.ArgUnnamed $ Psl.Argument.StringExpr "enum_name"]
                    ]
      Megaparsec.parse Psl.Parser.enum "" source `shouldBe` Right expectedAst

    it "Commented out fields" $ do
      let source =
            T.unpack
              [trimming|
                enum Role {
                  USER
                  // ADMIN @map("ADMIN_MAPPING")

                  @@map("enum_name")
                }
              |]
          expectedAst =
            Psl.Enum.Enum
              "Role"
              $ Psl.WithCtx.empty
                <$> [ Psl.Enum.ElementValue "USER" [],
                      Psl.Enum.ElementBlockAttribute $
                        Psl.Attribute.Attribute
                          "map"
                          [Psl.Argument.ArgUnnamed $ Psl.Argument.StringExpr "enum_name"]
                    ]
      Megaparsec.parse Psl.Parser.enum "" source `shouldBe` Right expectedAst
