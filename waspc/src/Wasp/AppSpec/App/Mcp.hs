{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.AppSpec.App.Mcp
  ( Mcp (..),
    McpScope (..),
    McpRateLimit (..),
    McpInsufficientScope (..),
    isWhoamiToolEnabled,
    getScopes,
    connectionEntityName,
    pendingActionEntityName,
    mcpEntityNames,
    mcpConnectionsFieldOnAuthEntityName,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Data (Data)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Wasp.AppSpec.Core.Ref (Ref)
import Wasp.AppSpec.Route (Route)
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)

data Mcp = Mcp
  { instructions :: String,
    consentRoute :: Ref Route,
    confirmRoute :: Maybe (Ref Route),
    whoamiTool :: Maybe Bool,
    scopes :: Maybe [McpScope],
    initialScopes :: Maybe [String],
    insufficientScope :: Maybe McpInsufficientScope,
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
      other -> fail $ "Unknown " ++ styleLiteral "McpRateLimit" ++ " kind: " ++ styleUserProvidedValue (T.unpack other) ++ "."

instance ToJSON McpRateLimit where
  toJSON RateLimitDisabled = object ["kind" .= ("disabled" :: T.Text)]
  toJSON (RateLimitEnabled maxRequests windowSeconds) =
    object
      [ "kind" .= ("enabled" :: T.Text),
        "maxRequests" .= maxRequests,
        "windowSeconds" .= windowSeconds
      ]

data McpInsufficientScope
  = StepUp
  | Hide
  deriving (Show, Eq, Data, Generic)

instance FromJSON McpInsufficientScope where
  parseJSON = withText "McpInsufficientScope" $ \case
    "stepUp" -> pure StepUp
    "hide" -> pure Hide
    other -> fail $ "Unknown " ++ styleLiteral "insufficientScope" ++ ": " ++ styleUserProvidedValue (T.unpack other) ++ ". Wasp supports " ++ styleUserProvidedValue "stepUp" ++ " and " ++ styleUserProvidedValue "hide" ++ "."

instance ToJSON McpInsufficientScope where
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
isWhoamiToolEnabled mcp = fromMaybe True mcp.whoamiTool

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
