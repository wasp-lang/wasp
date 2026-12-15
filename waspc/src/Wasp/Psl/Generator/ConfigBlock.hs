module Wasp.Psl.Generator.ConfigBlock
  ( generateConfigBlockKeyValuePairs,
  )
where

import Wasp.Psl.Ast.ConfigBlock qualified as Psl.ConfigBlock
import Wasp.Psl.Generator.Argument (generateExpression)
import Wasp.Psl.Generator.Common (PslSource)

generateConfigBlockKeyValuePairs :: [Psl.ConfigBlock.KeyValuePair] -> PslSource
generateConfigBlockKeyValuePairs keyValues = unlines $ generateConfigBlockKeyValuePair <$> keyValues
  where
    generateConfigBlockKeyValuePair (Psl.ConfigBlock.KeyValuePair key value) = key ++ " = " ++ generateExpression value
