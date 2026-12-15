{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Wasp.Generator.Crud
  ( getCrudOperationJson,
    getCrudFilePath,
    makeCrudOperationKeyAndJsonPair,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types qualified as Aeson.Types
import Data.Maybe (fromJust, fromMaybe)
import StrongPath (File', Path', Rel)
import StrongPath qualified as SP
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Crud qualified as AS.Crud
import Wasp.Generator.Common (makeJsArrayFromHaskellList)
import Wasp.Generator.Crud.Routes qualified as Routes
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Util qualified as Util

getCrudOperationJson :: AS.Crud.Crud -> Psl.Model.Field -> Aeson.Value
getCrudOperationJson crud idField =
  object
    [ "name" .= crud.name,
      "operations" .= object (map getDataForOperation crudOperations),
      "entityUpper" .= crudEntityName,
      "entityLower" .= Util.toLowerFirst crudEntityName,
      "entitiesArray" .= makeJsArrayFromHaskellList [crudEntityName],
      "idFieldName" .= idField.name
    ]
  where
    crudEntityName = AS.refName crud.entity

    crudOperations = AS.Crud.toOperationList crud.operations

    getDataForOperation :: (AS.Crud.CrudOperation, AS.Crud.CrudOperationOptions) -> Aeson.Types.Pair
    getDataForOperation (operation, options) =
      makeCrudOperationKeyAndJsonPair
        operation
        ( object
            [ "route" .= Routes.getRoute operation,
              "fullPath" .= Routes.makeFullPath crud.name operation,
              "isPublic" .= fromMaybe False options.isPublic
            ]
        )

getCrudFilePath :: String -> String -> Path' (Rel r) File'
getCrudFilePath crudName ext = fromJust (SP.parseRelFile (crudName ++ "." ++ ext))

-- Produces a pair of the operation name and arbitrary json value.
-- For example, for operation CrudOperation.Get and json value { "route": "get" },
-- this function will produce a pair ("Get", { "route": "get" }).
makeCrudOperationKeyAndJsonPair :: AS.Crud.CrudOperation -> Aeson.Value -> Aeson.Types.Pair
makeCrudOperationKeyAndJsonPair operation json = key .= json
  where
    key = Key.fromString . show $ operation
