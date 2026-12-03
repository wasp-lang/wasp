module Wasp.Cli.WatcherEvent
  ( WatcherEvent (..),
    watcherStatusAfter,
  )
where

import Data.Time.Clock (UTCTime)
import Wasp.Cli.ProjectLock.Data (WatcherStatus (..))
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

data WatcherEvent
  = WatchStarted
  | -- | Comes for every file change, also for the ones that don't lead to a
    -- recompile.
    FileChanged UTCTime
  | -- | Comes once per recompile, as soon as the first of its changes arrives.
    ChangeDetected
  | Compiled CompileOutcome

watcherStatusAfter :: WatcherEvent -> Maybe WatcherStatus
watcherStatusAfter = \case
  WatchStarted -> Just UpToDate
  FileChanged _ -> Nothing
  ChangeDetected -> Just Compiling
  Compiled (SuccessfulCompile _ _) -> Just UpToDate
  Compiled (FailedCompile _) -> Just CompilationFailed
