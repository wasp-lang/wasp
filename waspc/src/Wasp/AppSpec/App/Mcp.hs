{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.AppSpec.App.Mcp
  ( Mcp (..),
    isWhoamiToolEnabled,
    connectionEntityName,
    mcpEntityNames,
    mcpConnectionsFieldOnAuthEntityName,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Data (Data)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)
import Wasp.AppSpec.Core.Ref (Ref)
import Wasp.AppSpec.Route (Route)

data Mcp = Mcp
  { instructions :: String,
    consentRoute :: Ref Route,
    enableWhoamiTool :: Maybe Bool
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

isWhoamiToolEnabled :: Mcp -> Bool
isWhoamiToolEnabled mcp = fromMaybe True mcp.enableWhoamiTool

connectionEntityName :: String
connectionEntityName = "McpConnection"

mcpEntityNames :: [String]
mcpEntityNames = [connectionEntityName]

mcpConnectionsFieldOnAuthEntityName :: String
mcpConnectionsFieldOnAuthEntityName = "mcpConnections"
