{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

-- | The app's MCP server: the `/mcp` endpoint and the OAuth server MCP
-- clients use to connect to a user's account. Experimental.
module Wasp.AppSpec.App.Mcp
  ( Mcp (..),
    isWhoamiEnabled,
    connectionEntityName,
    mcpEntityNames,
    mcpConnectionsFieldOnUserEntityName,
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
    -- | Where the app shows the consent form. Also the OAuth authorization endpoint.
    consentRoute :: Ref Route,
    whoami :: Maybe Bool
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

isWhoamiEnabled :: Mcp -> Bool
isWhoamiEnabled mcp = fromMaybe True mcp.whoami

-- | The entities Wasp injects into the Prisma schema for MCP (see
-- Wasp.Generator.DbGenerator.Mcp).
connectionEntityName :: String
connectionEntityName = "McpConnection"

-- | Names users can't give their own entities when MCP is on.
mcpEntityNames :: [String]
mcpEntityNames = [connectionEntityName]

-- | The relation Wasp adds to the user entity.
mcpConnectionsFieldOnUserEntityName :: String
mcpConnectionsFieldOnUserEntityName = "mcpConnections"
