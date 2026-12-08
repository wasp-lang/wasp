{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Generator.ServerGenerator.ServerStatus
  ( ServerStatus (..),
    ServerDownReason (..),
    ServerLifecycleEvent (..),
    initialServerStatus,
    transitionServerStatus,
    serverDownReasonJsonPairs,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Pair, Parser)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))

data ServerStatus
  = -- | Carries the start time of the compile the running server was built for.
    ServerRunning UTCTime
  | ServerUpdating
  | ServerDown ServerDownReason
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data ServerDownReason
  = ServerCompilationFailed
  | ServerBundlingFailed
  | ServerProcessExited ExitCode
  deriving (Show, Eq)

instance ToJSON ServerDownReason where
  toJSON = object . serverDownReasonJsonPairs

serverDownReasonJsonPairs :: ServerDownReason -> [Pair]
serverDownReasonJsonPairs = \case
  CompileFailed -> ["reason" .= ("CompilationFailed" :: String)]
  BundleFailed -> ["reason" .= ("BundleFailed" :: String)]
  ProcessExited ExitSuccess -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int)]
  ProcessExited (ExitFailure code) -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= code]

instance FromJSON ServerDownReason where
  parseJSON = withObject "ServerDownReason" $ \obj ->
    (obj .: "reason" :: Parser String) >>= \case
      "CompilationFailed" -> return CompileFailed
      "BundleFailed" -> return BundleFailed
      "ProcessExited" -> ProcessExited . toExitCode <$> obj .: "exitCode"
      reason -> fail $ "Unknown server down reason: " ++ reason
    where
      toExitCode 0 = ExitSuccess
      toExitCode code = ExitFailure code

data ServerLifecycleEvent
  = ServerUpdateStarted
  | ServerStarted UTCTime
  | ServerUpToDate UTCTime
  | ServerCompileFailed
  | ServerBundleFailed
  | ServerExited ExitCode

-- | The first thing the controller does is bundle and start the server, so it
-- starts out as updating.
initialServerStatus :: ServerStatus
initialServerStatus = ServerUpdating

transitionServerStatus :: ServerLifecycleEvent -> ServerStatus -> ServerStatus
transitionServerStatus event currentStatus = case (event, currentStatus) of
  (ServerUpdateStarted, _) -> ServerUpdating
  (ServerStarted compileStartTime, _) -> ServerRunning compileStartTime
  (ServerCompileFailed, _) -> ServerDown ServerCompilationFailed
  (ServerBundleFailed, _) -> ServerDown ServerBundlingFailed
  -- Only a running server accepts a newer compile timestamp. Otherwise a late
  -- event after a crash could flip status from ServerDown back to ServerRunning.
  (ServerUpToDate compileStartTime, ServerRunning _) -> ServerRunning compileStartTime
  -- Only a running server's exit marks it down. If status is already ServerUpdating,
  -- this exit arrived late from the previous server being replaced.
  (ServerExited exitCode, ServerRunning _) -> ServerDown $ ServerProcessExited exitCode
  (_, otherStatus) -> otherStatus
