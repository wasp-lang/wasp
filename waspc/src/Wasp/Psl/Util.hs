module Wasp.Psl.Util where

import Data.Foldable (find)
import Wasp.Psl.Ast.Argument qualified as Psl.Argument
import Wasp.Psl.Ast.Attribute qualified as Psl.Attribute
import Wasp.Psl.Ast.Common (Name)
import Wasp.Psl.Ast.ConfigBlock (Identifier)
import Wasp.Psl.Ast.ConfigBlock qualified as Psl.ConfigBlock
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Psl.Ast.WithCtx (WithCtx (WithCtx))

getModelFields :: Psl.Model.Body -> [Psl.Model.Field]
getModelFields (Psl.Model.Body elements) =
  [field | WithCtx (Psl.Model.ElementField field) _ <- elements]

findIdField :: Psl.Model.Body -> Maybe Psl.Model.Field
findIdField body = find isIdField (getModelFields body)
  where
    isIdField :: Psl.Model.Field -> Bool
    isIdField Psl.Model.Field {attrs} = any (\attr -> attr.attrName == attrNameAssociatedWitIdField) attrs

    -- We define an ID field as a field that has the @id attribute.
    attrNameAssociatedWitIdField :: String
    attrNameAssociatedWitIdField = "id"

doesPslFieldHaveAttribute :: Name -> Psl.Model.Field -> Bool
doesPslFieldHaveAttribute name Psl.Model.Field {attrs} = any ((== name) . Psl.Attribute.attrName) attrs

findPrismaConfigBlockKeyValuePair :: Identifier -> [Psl.ConfigBlock.KeyValuePair] -> Maybe Psl.Argument.Expression
findPrismaConfigBlockKeyValuePair searchKey =
  fmap (\(Psl.ConfigBlock.KeyValuePair _ value) -> value)
    . find (\(Psl.ConfigBlock.KeyValuePair key _) -> key == searchKey)
