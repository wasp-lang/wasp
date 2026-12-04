module Wasp.Generator.ServerGenerator.ServerStatus
  ( ServerStatus (..),
    ServerDownReason (..),
    initialServerStatus,
  )
where

import Data.Aeson (FromJSON (..), Object, ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser)
import Data.Time.Clock (UTCTime)
import System.Exit (ExitCode (..))

-- | The compile times are the start times of the compiles that the servers
-- were built for.
data ServerStatus
  = ServerRunning UTCTime
  | -- | With 'Just' while an older server still runs.
    ServerUpdating (Maybe UTCTime)
  | ServerDown ServerDownReason
  deriving (Show, Eq)

data ServerDownReason = CompileFailed | BundleFailed | ProcessExited ExitCode
  deriving (Show, Eq)

-- | The first thing the controller does is bundle and start the server, so it
-- starts out as updating.
initialServerStatus :: ServerStatus
initialServerStatus = ServerUpdating Nothing

instance ToJSON ServerStatus where
  toJSON = \case
    ServerRunning compileStartedAt -> object [statusPair "Running", "compileStartedAt" .= compileStartedAt]
    ServerUpdating maybeCompileStartedAt -> object [statusPair "Updating", "compileStartedAt" .= maybeCompileStartedAt]
    ServerDown downReason -> object $ statusPair "Down" : downReasonPairs downReason
    where
      statusPair :: String -> Pair
      statusPair = ("status" .=)

      downReasonPairs = \case
        CompileFailed -> [reasonPair "CompileFailed"]
        BundleFailed -> [reasonPair "BundleFailed"]
        ProcessExited exitCode -> [reasonPair "ProcessExited", "exitCode" .= exitCodeToInt exitCode]

      reasonPair :: String -> Pair
      reasonPair = ("reason" .=)

instance FromJSON ServerStatus where
  parseJSON = withObject "ServerStatus" $ \serverStatus ->
    (serverStatus .: "status" :: Parser String) >>= \case
      "Running" -> ServerRunning <$> serverStatus .: "compileStartedAt"
      "Updating" -> ServerUpdating <$> serverStatus .:? "compileStartedAt"
      "Down" -> ServerDown <$> parseDownReason serverStatus
      status -> fail $ "Unknown server status: " ++ status
    where
      parseDownReason :: Object -> Parser ServerDownReason
      parseDownReason serverStatus =
        (serverStatus .: "reason" :: Parser String) >>= \case
          "CompileFailed" -> return CompileFailed
          "BundleFailed" -> return BundleFailed
          "ProcessExited" -> ProcessExited . intToExitCode <$> serverStatus .: "exitCode"
          reason -> fail $ "Unknown server down reason: " ++ reason

exitCodeToInt :: ExitCode -> Int
exitCodeToInt = \case
  ExitSuccess -> 0
  ExitFailure code -> code

intToExitCode :: Int -> ExitCode
intToExitCode = \case
  0 -> ExitSuccess
  code -> ExitFailure code
