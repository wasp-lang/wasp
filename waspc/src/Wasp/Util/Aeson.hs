module Wasp.Util.Aeson
  ( encodeToText,
    encodePrettyToText,
    decodeFromString,
    encodeToString,
  )
where

import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
import Data.Aeson.Encode.Pretty (encodePrettyToTextBuilder)
import Data.Aeson.Text (encodeToTextBuilder)
import Data.ByteString.Lazy.UTF8 qualified as BS
import Data.Text (Text)
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy.Builder (toLazyText)

encodeToText :: (ToJSON a) => a -> Text
encodeToText = toStrict . toLazyText . encodeToTextBuilder

encodePrettyToText :: (ToJSON a) => a -> Text
encodePrettyToText = toStrict . toLazyText . encodePrettyToTextBuilder

decodeFromString :: (FromJSON a) => String -> Either String a
decodeFromString = eitherDecode . BS.fromString

encodeToString :: (ToJSON a) => a -> String
encodeToString = BS.toString . encode
