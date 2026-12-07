{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Generator.ServerGenerator.ServerStatus
  ( ServerStatus (..),
    ServerDownReason (..),
    ServerLifecycleEvent (..),
    initialServerStatus,
    transitionServerStatus,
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

data ServerLifecycleEvent
  = UpdateStarted
  | ServerStarted UTCTime
  | RunningServerUpToDate UTCTime
  | ServerCompileFailed
  | ServerBundleFailed
  | ServerExited ExitCode

-- | The first thing the controller does is bundle and start the server, so it
-- starts out as updating.
initialServerStatus :: ServerStatus
initialServerStatus = ServerUpdating

transitionServerStatus :: ServerLifecycleEvent -> ServerStatus -> ServerStatus
transitionServerStatus event currentStatus = case (event, currentStatus) of
  (UpdateStarted, _) -> ServerUpdating
  (ServerStarted compileStartTime, _) -> ServerRunning compileStartTime
  (ServerCompileFailed, _) -> ServerDown CompileFailed
  (ServerBundleFailed, _) -> ServerDown BundleFailed
  -- Only a running server moves to a newer compile or goes down on exit:
  --   - A crashed server's job can still be finishing when a NoChange compile arrives.
  --   - While bundling a replacement (ServerUpdating), the old process exiting is already handled.
  (RunningServerUpToDate compileStartTime, ServerRunning _) -> ServerRunning compileStartTime
  (ServerExited exitCode, ServerRunning _) -> ServerDown $ ProcessExited exitCode
  (_, otherStatus) -> otherStatus
