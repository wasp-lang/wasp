{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Where an operation is available, keyed by surface: the client (default)
-- and MCP agents.
module Wasp.AppSpec.Expose
  ( Expose (..),
    McpTool (..),
    McpDestructive (..),
    isExposedToClient,
    getMcpTool,
    getMcpToolName,
    isDestructive,
    getDescribe,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Data (Data)
import Data.Maybe (fromMaybe, isJust)
import GHC.Generics (Generic)
import Wasp.AppSpec.App.Mcp (InsufficientScope)
import Wasp.AppSpec.ExtImport (ExtImport)
import Wasp.Util (camelToSnakeCase)

data Expose = Expose
  { client :: Maybe Bool,
    mcp :: Maybe McpTool
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

newtype McpDestructive = McpDestructive
  { describe :: Maybe ExtImport
  }
  deriving stock (Show, Eq, Data, Generic)
  deriving anyclass (FromJSON, ToJSON)

data McpTool = McpTool
  { name :: Maybe String,
    title :: Maybe String,
    -- | The scope (from @app.mcp.scopes@) a connection needs to see and call the tool.
    scope :: Maybe String,
    -- | Overrides @app.mcp.insufficientScope@ for this tool.
    insufficientScope :: Maybe InsufficientScope,
    description :: String,
    input :: ExtImport,
    -- | A zod schema used to validate and filter the tool's result.
    output :: Maybe ExtImport,
    idempotent :: Maybe Bool,
    openWorld :: Maybe Bool,
    destructive :: Maybe McpDestructive
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

isDestructive :: McpTool -> Bool
isDestructive = isJust . (.destructive)

getDescribe :: McpTool -> Maybe ExtImport
getDescribe tool = tool.destructive >>= (.describe)

isExposedToClient :: Maybe Expose -> Bool
isExposedToClient = maybe True (fromMaybe True . client)

getMcpTool :: Maybe Expose -> Maybe McpTool
getMcpTool expose = expose >>= mcp

getMcpToolName :: String -> McpTool -> String
getMcpToolName operationName tool = fromMaybe (camelToSnakeCase operationName) tool.name
