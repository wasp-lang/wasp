module Wasp.Generator.ServerGenerator.ServerStatus
  ( ServerStatus (..),
    ServerDownReason (..),
    ServerLifecycleEvent (..),
    initialServerStatus,
    transitionServerStatus,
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
