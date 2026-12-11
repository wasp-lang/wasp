module Wasp.Generator.ServerGenerator.ServerStatus
  ( CompileStartTime,
    ServerStatus (..),
    ServerDownReason (..),
    ServerLifecycleEvent (..),
    initialServerStatus,
    transitionServerStatus,
  )
where

import Data.Time.Clock (UTCTime)
import System.Exit (ExitCode (..))

type CompileStartTime = UTCTime

data ServerStatus
  = ServerRunning CompileStartTime
  | ServerUpdating
  | ServerDown ServerDownReason
  deriving (Show, Eq)

data ServerDownReason
  = ServerCompilationFailed
  | ServerBundlingFailed
  | ServerProcessExited ExitCode
  deriving (Show, Eq)

data ServerLifecycleEvent
  = ServerUpdateStarted
  | ServerStarted CompileStartTime
  | ServerUpToDate CompileStartTime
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
