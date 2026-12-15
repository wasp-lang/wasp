module Wasp.AppSpec.JSON
  ( JSON (..),
    emptyObject,
    nullValue,
  )
where

import Data.Aeson qualified as Aeson
import Data.Aeson.Text qualified as Aeson.Text
import Data.Aeson.Types qualified as Aeson.Types
import Data.Data (Data)
import Data.Text.Lazy qualified as TextL

newtype JSON = JSON Aeson.Value
  deriving (Eq, Data)

instance Show JSON where
  show (JSON val) = TextL.unpack . Aeson.Text.encodeToLazyText $ val

instance Aeson.ToJSON JSON where
  toJSON (JSON val) = val

instance Aeson.FromJSON JSON where
  parseJSON val = return $ JSON val

emptyObject :: JSON
emptyObject = JSON Aeson.Types.emptyObject

nullValue :: JSON
nullValue = JSON Aeson.Types.Null
