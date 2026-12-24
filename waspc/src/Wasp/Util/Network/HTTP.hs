module Wasp.Util.Network.HTTP
  ( HttpJsonError (..),
    httpGetBytes,
    httpGetJSON,
    httpPostJSON,
    checkUrlExists,
  )
where

import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Aeson (FromJSON, ToJSON)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BL
import Network.HTTP.Conduit qualified as HTTP.C
import Network.HTTP.Simple qualified as HTTP
import Network.HTTP.Types.Status (statusIsSuccessful)
import UnliftIO.Exception (throwIO, try)

data HttpJsonError
  = HttpRequestError String
  | JsonDecodeError String
  deriving (Show, Eq)

httpGetBytes :: (MonadIO m) => String -> m BL.ByteString
httpGetBytes url = liftIO $ do
  request <- HTTP.setRequestMethod "GET" <$> HTTP.parseRequestThrow url
  HTTP.getResponseBody <$> HTTP.httpLBS request

httpGetJSON :: (MonadIO m, FromJSON a) => String -> m (Either HttpJsonError a)
httpGetJSON url = liftIO $ do
  requestResult <- try $ do
    request <- HTTP.setRequestMethod "GET" <$> HTTP.parseRequest url
    httpJSONThatThrowsIfNot2xx request

  return $ case requestResult of
    Left (err :: HTTP.HttpException) -> Left $ HttpRequestError (show err)
    Right (Left decodeErr) -> Left $ JsonDecodeError decodeErr
    Right (Right val) -> Right val

-- | Sends a POST request with a JSON-encoded body.
-- Note: the response status is discarded, so non-2xx responses (e.g. 400 or 500) still return @()@.
httpPostJSON :: (MonadIO m, ToJSON a) => String -> a -> m ()
httpPostJSON url body = liftIO $ do
  request <-
    HTTP.setRequestMethod "POST"
      . HTTP.setRequestBodyJSON body
      <$> HTTP.parseRequest url

  void $ HTTP.httpNoBody request

-- | Throws an HttpException if status is not 2xx.
-- Returns JSON parse error as Left if JSON parsing failed.
httpJSONThatThrowsIfNot2xx :: (MonadIO m, FromJSON a) => HTTP.Request -> m (Either String a)
httpJSONThatThrowsIfNot2xx request = do
  response <- HTTP.httpLBS request

  let statusCode = HTTP.getResponseStatusCode response
  when (statusCode < 200 || statusCode >= 300)
    $ throwIO
    $ HTTP.HttpExceptionRequest request (HTTP.C.StatusCodeException (void response) "")

  return $ Aeson.eitherDecode $ HTTP.getResponseBody response

checkUrlExists :: (MonadIO m) => String -> m Bool
checkUrlExists url = liftIO $ do
  res <- httpHeadRequest url
  return $ statusIsSuccessful $ HTTP.getResponseStatus res

httpHeadRequest :: String -> IO (HTTP.Response ())
httpHeadRequest url = do
  req <-
    HTTP.setRequestIgnoreStatus
      . HTTP.setRequestMethod "HEAD"
      <$> HTTP.parseRequest url

  HTTP.httpNoBody req
