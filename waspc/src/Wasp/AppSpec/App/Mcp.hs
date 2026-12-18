{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.AppSpec.App.Mcp
  ( Mcp (..),
    McpScope (..),
    McpRateLimit (..),
    InsufficientScope (..),
    isWhoamiToolEnabled,
    getScopes,
    connectionEntityName,
    pendingActionEntityName,
    mcpEntityNames,
    mcpConnectionsFieldOnAuthEntityName,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import Data.Data (Data)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Wasp.AppSpec.Core.Ref (Ref)
import Wasp.AppSpec.Route (Route)

data Mcp = Mcp
  { instructions :: String,
    consentRoute :: Ref Route,
    confirmRoute :: Maybe (Ref Route),
    enableWhoamiTool :: Maybe Bool,
    scopes :: Maybe [McpScope],
    initialScopes :: Maybe [String],
    insufficientScope :: Maybe InsufficientScope,
    rateLimit :: Maybe McpRateLimit
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

data McpRateLimit
  = RateLimitDisabled
  | RateLimitEnabled
      { maxRequests :: Maybe Integer,
        windowSeconds :: Maybe Integer
      }
  deriving (Show, Eq, Data, Generic)

instance FromJSON McpRateLimit where
  parseJSON = withObject "McpRateLimit" $ \obj -> do
    kind <- obj .: "kind"
    case (kind :: T.Text) of
      "disabled" -> pure RateLimitDisabled
      "enabled" -> RateLimitEnabled <$> obj .:? "maxRequests" <*> obj .:? "windowSeconds"
      other -> fail $ "Unknown McpRateLimit kind: " ++ show other

instance ToJSON McpRateLimit where
  toJSON RateLimitDisabled = object ["kind" .= ("disabled" :: T.Text)]
  toJSON (RateLimitEnabled maxReqs windowSecs) =
    object
      [ "kind" .= ("enabled" :: T.Text),
        "maxRequests" .= maxReqs,
        "windowSeconds" .= windowSecs
      ]

data InsufficientScope
  = StepUp
  | Hide
  deriving (Show, Eq, Data, Generic)

instance FromJSON InsufficientScope where
  parseJSON = withText "InsufficientScope" $ \case
    "stepUp" -> pure StepUp
    "hide" -> pure Hide
    other -> fail $ "Unknown insufficientScope: " ++ show other

instance ToJSON InsufficientScope where
  toJSON StepUp = Aeson.String "stepUp"
  toJSON Hide = Aeson.String "hide"

data McpScope = McpScope
  { name :: String,
    label :: String,
    description :: Maybe String,
    implies :: Maybe [String]
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

isWhoamiToolEnabled :: Mcp -> Bool
isWhoamiToolEnabled mcp = fromMaybe True mcp.enableWhoamiTool

getScopes :: Mcp -> [McpScope]
getScopes mcp = fromMaybe [] mcp.scopes

connectionEntityName :: String
connectionEntityName = "McpConnection"

pendingActionEntityName :: String
pendingActionEntityName = "McpPendingAction"

mcpEntityNames :: [String]
mcpEntityNames = [connectionEntityName, pendingActionEntityName]

mcpConnectionsFieldOnAuthEntityName :: String
mcpConnectionsFieldOnAuthEntityName = "mcpConnections"
