module Wasp.Cli.WatcherEvent
  ( WatcherEvent (..),
    generatedAppStatusAfter,
  )
where

import Data.Time.Clock (UTCTime)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.Start (CompileChanges)
import Wasp.Project.RunConfig (ProjectRunConfig)

data WatcherEvent
  = WatchStarted
  | -- | Comes for every file change, also for the ones that don't lead to a
    -- recompile.
    FileChanged UTCTime
  | -- | Comes once per recompile, as soon as the first of its changes arrives.
    ChangeDetected
  | CompileSucceeded ProjectRunConfig CompileChanges DbMigrationStatus
  | CompileFailed

generatedAppStatusAfter :: WatcherEvent -> Maybe GeneratedAppStatus
generatedAppStatusAfter = \case
  WatchStarted -> Just UpToDate
  FileChanged _ -> Nothing
  ChangeDetected -> Just Compiling
  CompileSucceeded {} -> Just UpToDate
  CompileFailed -> Just CompilationFailed
