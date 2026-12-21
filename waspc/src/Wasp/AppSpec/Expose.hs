{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

-- | Where an operation is available, keyed by surface: the client (default)
-- and MCP agents.
module Wasp.AppSpec.Expose
  ( Expose (..),
    isExposedToClient,
    getMcpTool,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Data (Data)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)
import Wasp.AppSpec.Expose.McpTool (McpTool)

data Expose = Expose
  { client :: Maybe Bool,
    mcp :: Maybe McpTool
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

isExposedToClient :: Maybe Expose -> Bool
isExposedToClient = maybe True (fromMaybe True . client)

getMcpTool :: Maybe Expose -> Maybe McpTool
getMcpTool expose = expose >>= mcp
