{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.AppSpec.Expose.McpTool
  ( McpTool (..),
    getName,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Data (Data)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)
import Wasp.AppSpec.App.Mcp (McpInsufficientScope)
import Wasp.AppSpec.ExtImport (ExtImport)
import Wasp.Util (camelToSnakeCase)

data McpTool = McpTool
  { name :: Maybe String,
    title :: Maybe String,
    scope :: Maybe String,
    insufficientScope :: Maybe McpInsufficientScope,
    description :: String,
    input :: ExtImport,
    output :: Maybe ExtImport,
    idempotent :: Maybe Bool,
    openWorld :: Maybe Bool
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

getName :: String -> McpTool -> String
getName operationName tool = fromMaybe (camelToSnakeCase operationName) tool.name
