module Wasp.Psl.Generator.Attribute
  ( generateAttribute,
  )
where

import Data.List (intercalate)
import qualified Wasp.Psl.Ast.Attribute as Psl.Attribute
import Wasp.Psl.Generator.Argument (generateArgument)
import Wasp.Psl.Generator.Common (PslSource)

generateAttribute :: Psl.Attribute.Attribute -> PslSource
generateAttribute attribute =
  "@"
    ++ attribute._attrName
    ++ if null attribute._attrArgs
      then ""
      else "(" ++ intercalate ", " (map generateArgument attribute._attrArgs) ++ ")"

-- TODO: I should make sure to skip attributes that are not known in prisma.
--   Or maybe it would be better if that was done in previous step, where
--   we basically edit the AST by kicking out those attributes.
