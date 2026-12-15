module Psl.Parser.TypeTest where

import Data.Text qualified as T
import NeatInterpolation (trimming)
import Test.Hspec
import Text.Megaparsec qualified as Megaparsec
import Wasp.Psl.Ast.Argument qualified as Psl.Argument
import Wasp.Psl.Ast.Attribute qualified as Psl.Attribute
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Psl.Ast.Type qualified as Psl.Type
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.Psl.Parser.Type qualified as Psl.Parser

spec_parsePslType :: Spec
spec_parsePslType = do
  describe "Type parsing" $ do
    it "Basic example" $ do
      let source =
            T.unpack
              [trimming|
                type Photo {
                  height Int    @default(200)
                  width  Int    @default(100)
                  url    String
                }
              |]
          expectedAst =
            Psl.Type.Type
              "Photo"
              ( Psl.Model.Body $
                  Psl.WithCtx.empty
                    <$> [ Psl.Model.ElementField
                            ( Psl.Model.Field
                                "height"
                                Psl.Model.Int
                                []
                                [ Psl.Attribute.Attribute
                                    "default"
                                    [ Psl.Argument.ArgUnnamed (Psl.Argument.NumberExpr "200")
                                    ]
                                ]
                            ),
                          Psl.Model.ElementField
                            ( Psl.Model.Field
                                "width"
                                Psl.Model.Int
                                []
                                [ Psl.Attribute.Attribute
                                    "default"
                                    [ Psl.Argument.ArgUnnamed (Psl.Argument.NumberExpr "100")
                                    ]
                                ]
                            ),
                          Psl.Model.ElementField
                            (Psl.Model.Field "url" Psl.Model.String [] [])
                        ]
              )

      Megaparsec.parse Psl.Parser.typeBlock "" source `shouldBe` Right expectedAst

    it "Commented out fields" $ do
      let source =
            T.unpack
              [trimming|
                type Photo {
                  height Int    @default(200)
                  // width  Int    @default(100)
                  url    String
                }
              |]
          expectedAst =
            Psl.Type.Type
              "Photo"
              ( Psl.Model.Body $
                  Psl.WithCtx.empty
                    <$> [ Psl.Model.ElementField
                            ( Psl.Model.Field
                                "height"
                                Psl.Model.Int
                                []
                                [ Psl.Attribute.Attribute
                                    "default"
                                    [ Psl.Argument.ArgUnnamed (Psl.Argument.NumberExpr "200")
                                    ]
                                ]
                            ),
                          Psl.Model.ElementField
                            (Psl.Model.Field "url" Psl.Model.String [] [])
                        ]
              )

      Megaparsec.parse Psl.Parser.typeBlock "" source `shouldBe` Right expectedAst
