{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Wasp.AppSpec.Expose.McpTool
  ( McpTool (..),
    McpDestructive (..),
    getName,
    isDestructive,
    getDescribe,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Data (Data)
import Data.Maybe (fromMaybe, isJust)
import GHC.Generics (Generic)
import Wasp.AppSpec.App.Mcp (McpInsufficientScope)
import Wasp.AppSpec.ExtImport (ExtImport)
import Wasp.Util (camelToSnakeCase)

newtype McpDestructive = McpDestructive
  { describe :: Maybe ExtImport
  }
  deriving stock (Show, Eq, Data, Generic)
  deriving anyclass (FromJSON, ToJSON)

data McpTool = McpTool
  { name :: Maybe String,
    title :: Maybe String,
    scope :: Maybe String,
    insufficientScope :: Maybe McpInsufficientScope,
    description :: String,
    input :: ExtImport,
    output :: Maybe ExtImport,
    idempotent :: Maybe Bool,
    openWorld :: Maybe Bool,
    destructive :: Maybe McpDestructive
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

getName :: String -> McpTool -> String
getName operationName tool = fromMaybe (camelToSnakeCase operationName) tool.name

isDestructive :: McpTool -> Bool
isDestructive = isJust . (.destructive)

getDescribe :: McpTool -> Maybe ExtImport
getDescribe tool = tool.destructive >>= (.describe)
