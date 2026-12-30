module Wasp.AppSpec.Core.Ref
  ( Ref (..),
    refName,
  )
where

import Data.Aeson (FromJSON, ToJSON (toJSON), object, withObject, (.:), (.=))
import Data.Aeson.Types (FromJSON (parseJSON))
import Data.Data (Data)
import Wasp.AppSpec.Core.IsDecl (IsDecl (declTypeName))
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)

-- | Reference to a part (declaration) of the app spec, by its name.
-- e.g. `Ref "HomePage" :: Ref Page` is a reference to a page that is declared under the name "HomePage".
data Ref a where
  Ref :: (IsDecl a) => String -> Ref a

deriving instance (Eq a) => Eq (Ref a)

deriving instance (Show a) => Show (Ref a)

deriving instance (IsDecl a, Data a) => Data (Ref a)

refName :: Ref a -> String
refName (Ref name) = name

instance (IsDecl a) => ToJSON (Ref a) where
  toJSON ref =
    object
      [ "name" .= refName ref,
        "declType" .= declTypeName @a
      ]

instance (IsDecl a) => FromJSON (Ref a) where
  parseJSON = withObject ("Ref " <> declTypeName @a) $ \v -> do
    name <- v .: "name"
    declType <- v .: "declType"
    if declType == declTypeName @a
      then pure $ Ref name
      else
        fail $
          "Expected "
            <> styleLiteral "declType"
            <> " to be "
            <> styleUserProvidedValue (declTypeName @a)
            <> ", but it was "
            <> styleUserProvidedValue declType
            <> "."
