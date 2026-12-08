module Wasp.Cli.WatcherEvent
  ( WatcherEvent (..),
    generatedAppStatusAfter,
  )
where

import Data.Time.Clock (UTCTime)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

data WatcherEvent
  = WatchStarted
  | -- | Comes for every file change, also for the ones that don't lead to a
    -- recompile.
    FileChanged UTCTime
  | -- | Comes once per recompile, as soon as the first of its changes arrives.
    ChangeDetected
  | Compiled CompileOutcome
  | DbMigrationChecked DbMigrationStatus

generatedAppStatusAfter :: WatcherEvent -> Maybe GeneratedAppStatus
generatedAppStatusAfter = \case
  WatchStarted -> Just UpToDate
  FileChanged _ -> Nothing
  ChangeDetected -> Just Compiling
  Compiled (SuccessfulCompile _ _) -> Just UpToDate
  Compiled FailedCompile -> Just CompilationFailed
  DbMigrationChecked _ -> Nothing
