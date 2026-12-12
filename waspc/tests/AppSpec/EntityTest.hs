module AppSpec.EntityTest where

import Test.Hspec
import Wasp.AppSpec.Entity (getIdField)
import qualified Wasp.AppSpec.Entity as Entity
import qualified Wasp.Psl.Ast.Attribute as Psl.Attribute
import qualified Wasp.Psl.Ast.Model as Psl.Model
import qualified Wasp.Psl.Ast.WithCtx as Psl.WithCtx

spec_AppSpecEntityTest :: Spec
spec_AppSpecEntityTest = do
  describe "getIdField" $ do
    it "Gets primary field from entity when it exists" $ do
      getIdField entityWithIdField `shouldBe` Just idField
    it "Returns Nothing if primary field doesn't exist" $ do
      getIdField entityWithoutIdField `shouldBe` Nothing
  where
    entityWithIdField =
      Entity.makeEntity
        $ Psl.Model.Model "Task"
        $ Psl.Model.Body
        $ Psl.WithCtx.empty
          <$> [ Psl.Model.ElementField idField,
                Psl.Model.ElementField someOtherField
              ]
    entityWithoutIdField =
      Entity.makeEntity
        $ Psl.Model.Model "Task"
        $ Psl.Model.Body
        $ Psl.WithCtx.empty
          <$> [ Psl.Model.ElementField someOtherField
              ]

    idField =
      Psl.Model.Field
        { Psl.Model.name = "id",
          Psl.Model._type = Psl.Model.Int,
          Psl.Model.attrs =
            [ Psl.Attribute.Attribute
                { Psl.Attribute.attrName = "id",
                  Psl.Attribute.attrArgs = []
                },
              Psl.Attribute.Attribute
                { Psl.Attribute.attrName = "unique",
                  Psl.Attribute.attrArgs = []
                }
            ],
          Psl.Model.typeModifiers = []
        }

    someOtherField =
      Psl.Model.Field
        { Psl.Model.name = "description",
          Psl.Model._type = Psl.Model.String,
          Psl.Model.attrs = [],
          Psl.Model.typeModifiers = []
        }
