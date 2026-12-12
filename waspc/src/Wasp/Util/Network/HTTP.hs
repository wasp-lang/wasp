module Wasp.Util.Network.HTTP
  ( httpJSONThatThrowsIfNot2xx,
    httpJSONFromUrl,
    checkUrlExists,
    downloadUrlToFile,
    postJSON_,
  )
where

import Control.Arrow ()
import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Aeson (FromJSON)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import qualified Network.HTTP.Conduit as HTTP.C
import qualified Network.HTTP.Simple as HTTP
import Network.HTTP.Types.Status (statusIsSuccessful)
import StrongPath (Abs, File, Path')
import qualified StrongPath as SP
import UnliftIO.Exception (throwIO)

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

httpJSONFromUrl :: (MonadIO m, FromJSON a) => String -> m (Either String a)
httpJSONFromUrl url = do
  request <- liftIO $ HTTP.parseRequest url
  httpJSONThatThrowsIfNot2xx request

downloadUrlToFile :: (MonadIO m) => String -> Path' Abs (File f) -> m ()
downloadUrlToFile url destinationPath =
  liftIO $ HTTP.C.simpleHttp url >>= BL.writeFile (SP.fromAbsFile destinationPath)

postJSON_ :: (MonadIO m, Aeson.ToJSON a) => String -> a -> m ()
postJSON_ url payload = do
  request <- liftIO $ HTTP.parseRequest url
  let postRequest = HTTP.setRequestMethod "POST" request
  void $ HTTP.httpNoBody (HTTP.setRequestBodyJSON payload postRequest)
