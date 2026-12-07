module Wasp.Generator.ServerGenerator.ServerStatus
  ( ServerStatus (..),
    ServerDownReason (..),
    initialServerStatus,
  )
where

import Data.Time.Clock (UTCTime)
import System.Exit (ExitCode (..))

data ServerStatus
  = -- | Carries the start time of the compile the running server was built for.
    ServerRunning UTCTime
  | ServerUpdating
  | ServerDown ServerDownReason
  deriving (Show, Eq)

data ServerDownReason = CompileFailed | BundleFailed | ProcessExited ExitCode
  deriving (Show, Eq)

-- | The first thing the controller does is bundle and start the server, so it
-- starts out as updating.
initialServerStatus :: ServerStatus
initialServerStatus = ServerUpdating
