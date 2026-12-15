{-# LANGUAGE PartialTypeSignatures #-}

module Generator.CrudTest where

import Data.Aeson (KeyValue ((.=)), Value, object)
import Data.Aeson.Types (Pair)
import StrongPath (relfileP)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.AppSpec.Core.Ref qualified as AS.Core.Ref
import Wasp.AppSpec.Crud qualified as AS.Crud
import Wasp.AppSpec.ExtImport qualified as AS.ExtImport
import Wasp.Generator.Crud (getCrudOperationJson)
import Wasp.Psl.Ast.Attribute qualified as Psl.Attribute
import Wasp.Psl.Ast.Model qualified as Psl.Model

spec_GeneratorCrudTest :: Spec
spec_GeneratorCrudTest = do
  describe "getCrudOperationJson" $ do
    it "returns empty operations list when no operations are defined" $ do
      getCrudOperationJson
        crudWithoutOperations
        primaryEntityField
        `shouldBe` mkOperationsJson []

    it "adds JSON for defined operations" $ do
      getCrudOperationJson
        crudWithoutOperations
          { AS.Crud.operations =
              AS.Crud.CrudOperations
                { get = defaultCrudOperationOptions,
                  getAll = defaultCrudOperationOptions,
                  create = defaultCrudOperationOptions,
                  update = Nothing,
                  delete = Nothing
                }
          }
        primaryEntityField
        `shouldBe` mkOperationsJson
          [ "Get" .= mkOperationJson "get" "crud/tasks/get" NotPublic,
            "GetAll" .= mkOperationJson "get-all" "crud/tasks/get-all" NotPublic,
            "Create" .= mkOperationJson "create" "crud/tasks/create" NotPublic
          ]

    it "returns proper JSON for public operations" $ do
      getCrudOperationJson
        AS.Crud.Crud
          { name = crudOperationsName,
            entity = AS.Core.Ref.Ref crudOperationEntityName,
            operations =
              AS.Crud.CrudOperations
                { get = publicCrudOperationOptions,
                  getAll = privateCrudOperationOptions,
                  create = publicCrudOperationOptions,
                  update = Nothing,
                  delete = Nothing
                }
          }
        primaryEntityField
        `shouldBe` mkOperationsJson
          [ "Get" .= mkOperationJson "get" "crud/tasks/get" Public,
            "GetAll" .= mkOperationJson "get-all" "crud/tasks/get-all" NotPublic,
            "Create" .= mkOperationJson "create" "crud/tasks/create" Public
          ]

    it "allows overrides of operations" $ do
      getCrudOperationJson
        crudWithoutOperations
          { AS.Crud.operations =
              AS.Crud.CrudOperations
                { get =
                    Just
                      ( AS.Crud.CrudOperationOptions
                          { isPublic = Just True,
                            overrideFn =
                              Just $
                                AS.ExtImport.ExtImport
                                  { AS.ExtImport.name = AS.ExtImport.ExtImportField "getTask",
                                    AS.ExtImport.path = SP.castRel [relfileP|bla/tasks.js|],
                                    AS.ExtImport.alias = Nothing
                                  }
                          }
                      ),
                  getAll = privateCrudOperationOptions,
                  create = publicCrudOperationOptions,
                  update = Nothing,
                  delete = Nothing
                }
          }
        primaryEntityField
        `shouldBe` mkOperationsJson
          [ "Get" .= mkOperationJson "get" "crud/tasks/get" Public,
            "GetAll" .= mkOperationJson "get-all" "crud/tasks/get-all" NotPublic,
            "Create" .= mkOperationJson "create" "crud/tasks/create" Public
          ]
  where
    crudOperationsName = "tasks"
    crudOperationEntityName = "Task"
    primaryEntityField =
      Psl.Model.Field
        { Psl.Model.name = "id",
          Psl.Model._type = Psl.Model.Int,
          Psl.Model.attrs =
            [ Psl.Attribute.Attribute
                { Psl.Attribute.attrName = "id",
                  Psl.Attribute.attrArgs = []
                }
            ],
          Psl.Model.typeModifiers = []
        }
    crudWithoutOperations =
      AS.Crud.Crud
        { name = crudOperationsName,
          entity = AS.Core.Ref.Ref crudOperationEntityName,
          operations =
            AS.Crud.CrudOperations
              { get = Nothing,
                getAll = Nothing,
                create = Nothing,
                update = Nothing,
                delete = Nothing
              }
        }
    defaultCrudOperationOptions =
      Just
        ( AS.Crud.CrudOperationOptions
            { isPublic = Nothing,
              overrideFn = Nothing
            }
        )
    publicCrudOperationOptions =
      Just
        ( AS.Crud.CrudOperationOptions
            { isPublic = Just True,
              overrideFn = Nothing
            }
        )
    privateCrudOperationOptions =
      Just
        ( AS.Crud.CrudOperationOptions
            { isPublic = Just False,
              overrideFn = Nothing
            }
        )

    mkOperationsJson :: [Pair] -> Value
    mkOperationsJson operations =
      object
        [ "name" .= crudOperationsName,
          "operations" .= object operations,
          "entitiesArray" .= ("[\"Task\"]" :: String),
          "idFieldName" .= ("id" :: String),
          "entityLower" .= ("task" :: String),
          "entityUpper" .= ("Task" :: String)
        ]

    mkOperationJson :: String -> String -> IsOperationPublic -> Value
    mkOperationJson route fullPath isPublic =
      object
        [ "route" .= route,
          "fullPath" .= fullPath,
          "isPublic" .= case isPublic of
            Public -> True
            NotPublic -> False
        ]

data IsOperationPublic = Public | NotPublic
