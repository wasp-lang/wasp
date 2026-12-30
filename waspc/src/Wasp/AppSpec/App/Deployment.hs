{-# LANGUAGE DeriveAnyClass #-}

module Wasp.AppSpec.App.Deployment
  ( Deployment (..),
    DeploymentMode (..),
  )
where

import Data.Aeson (FromJSON (parseJSON), ToJSON (toJSON), Value (String), withText)
import Data.Data (Data)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Wasp.Util.TextStyle (styleUserProvidedValue)

data Deployment = Deployment
  { mode :: Maybe DeploymentMode
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

data DeploymentMode = Split
  deriving (Show, Eq, Data, Generic)

instance FromJSON DeploymentMode where
  parseJSON = withText "DeploymentMode" $ \deploymentMode ->
    case deploymentMode of
      "split" -> pure Split
      _ -> fail $ "Unknown deployment mode: " ++ styleUserProvidedValue (T.unpack deploymentMode) ++ ". Wasp supports " ++ styleUserProvidedValue "split" ++ "."

instance ToJSON DeploymentMode where
  toJSON Split = String "split"
