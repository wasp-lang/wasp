module Psl.Parser.ViewTest where

import Data.Text qualified as T
import NeatInterpolation (trimming)
import Test.Hspec
import Text.Megaparsec qualified as Megaparsec
import Wasp.Psl.Ast.Attribute qualified as Psl.Attribute
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Psl.Ast.View qualified as Psl.View
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.Psl.Parser.View qualified as Psl.Parser

spec_parsePslView :: Spec
spec_parsePslView = do
  describe "View parsing" $ do
    it "Basic example" $ do
      let source =
            T.unpack
              [trimming|
                view UserInfo {
                  id    Int?
                  email String?
                  name  String?
                  bio   String?

                  @@ignore
                }
              |]
          expectedAst =
            Psl.View.View
              "UserInfo"
              ( Psl.Model.Body $
                  Psl.WithCtx.empty
                    <$> [ Psl.Model.ElementField
                            (Psl.Model.Field "id" Psl.Model.Int [Psl.Model.Optional] []),
                          Psl.Model.ElementField
                            (Psl.Model.Field "email" Psl.Model.String [Psl.Model.Optional] []),
                          Psl.Model.ElementField
                            (Psl.Model.Field "name" Psl.Model.String [Psl.Model.Optional] []),
                          Psl.Model.ElementField
                            (Psl.Model.Field "bio" Psl.Model.String [Psl.Model.Optional] []),
                          Psl.Model.ElementBlockAttribute
                            (Psl.Attribute.Attribute "ignore" [])
                        ]
              )

      Megaparsec.parse Psl.Parser.view "" source `shouldBe` Right expectedAst

    it "Commented out fields" $ do
      let source =
            T.unpack
              [trimming|
                view UserInfo {
                  id    Int?
                  email String?
                  // name  String?
                  bio   String?

                  @@ignore
                }
              |]
          expectedAst =
            Psl.View.View
              "UserInfo"
              ( Psl.Model.Body $
                  Psl.WithCtx.empty
                    <$> [ Psl.Model.ElementField
                            ( Psl.Model.Field
                                "id"
                                Psl.Model.Int
                                [ Psl.Model.Optional
                                ]
                                []
                            ),
                          Psl.Model.ElementField
                            ( Psl.Model.Field
                                "email"
                                Psl.Model.String
                                [ Psl.Model.Optional
                                ]
                                []
                            ),
                          Psl.Model.ElementField
                            ( Psl.Model.Field
                                "bio"
                                Psl.Model.String
                                [ Psl.Model.Optional
                                ]
                                []
                            ),
                          Psl.Model.ElementBlockAttribute
                            (Psl.Attribute.Attribute "ignore" [])
                        ]
              )

      Megaparsec.parse Psl.Parser.view "" source `shouldBe` Right expectedAst
