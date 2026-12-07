{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Generator.ServerGenerator.ServerStatus
  ( ServerStatus (..),
    ServerDownReason (..),
    initialServerStatus,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))

data ServerStatus
  = -- | Carries the start time of the compile the running server was built for.
    ServerRunning UTCTime
  | ServerUpdating
  | ServerDown ServerDownReason
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data ServerDownReason = CompileFailed | BundleFailed | ProcessExited ExitCode
  deriving (Show, Eq)

instance ToJSON ServerDownReason where
  toJSON = \case
    CompileFailed -> object ["reason" .= ("CompileFailed" :: String)]
    BundleFailed -> object ["reason" .= ("BundleFailed" :: String)]
    ProcessExited ExitSuccess -> object ["reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int)]
    ProcessExited (ExitFailure code) -> object ["reason" .= ("ProcessExited" :: String), "exitCode" .= code]

instance FromJSON ServerDownReason where
  parseJSON = withObject "ServerDownReason" $ \obj ->
    (obj .: "reason" :: Parser String) >>= \case
      "CompileFailed" -> return CompileFailed
      "BundleFailed" -> return BundleFailed
      "ProcessExited" -> ProcessExited . toExitCode <$> obj .: "exitCode"
      reason -> fail $ "Unknown server down reason: " ++ reason
    where
      toExitCode 0 = ExitSuccess
      toExitCode code = ExitFailure code

-- | The first thing the controller does is bundle and start the server, so it
-- starts out as updating.
initialServerStatus :: ServerStatus
initialServerStatus = ServerUpdating
