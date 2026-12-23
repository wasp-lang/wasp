module Wasp.Util.Json
  ( updateJsonFile,
    readJsonFile,
    writeJsonFile,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON, ToJSON, Value (..), decodeFileStrict, eitherDecode, encodeFile)
import StrongPath (Abs, File, Path', fromAbsFile)
import Wasp.Util.IO qualified as IOUtil

updateJsonFile :: (Value -> Value) -> Path' Abs (File a) -> IO (Either String ())
updateJsonFile updateFn jsonFilePath = runExceptT $ do
  jsonContent <- ExceptT $ eitherDecode <$> IOUtil.readFileBytes jsonFilePath
  liftIO $ writeJsonFile jsonFilePath $ updateFn jsonContent

readJsonFile :: (FromJSON a) => Path' Abs (File f) -> IO (Maybe a)
readJsonFile = decodeFileStrict . fromAbsFile

writeJsonFile :: (ToJSON a) => Path' Abs (File f) -> a -> IO ()
writeJsonFile = encodeFile . fromAbsFile
