module Wasp.Cli.WatcherEvent
  ( WatcherEvent (..),
  )
where

import Data.Time.Clock (UTCTime)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.Start (CompileChanges)
import Wasp.Project.RunConfig (ProjectRunConfig)

data WatcherEvent
  = WatchStarted
  | -- | Comes for every file change, also for the ones that don't lead to a
    -- recompile.
    FileChanged UTCTime
  | -- | Comes once per recompile, as soon as the first of its changes arrives.
    RecompileTriggered
  | CompileSucceeded ProjectRunConfig CompileChanges DbMigrationStatus
  | CompileFailed
