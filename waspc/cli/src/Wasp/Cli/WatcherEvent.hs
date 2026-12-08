module Wasp.Cli.WatcherEvent
  ( WatcherEvent (..),
  )
where

import Data.Time.Clock (UTCTime)
import Wasp.Generator.ServerGenerator.Start (CompileOutcome (..))

data WatcherEvent
  = WatchStarted
  | -- | Comes for every file change, also for the ones that don't lead to a
    -- recompile.
    FileChanged UTCTime
  | -- | Comes once per recompile, as soon as the first of its changes arrives.
    RecompileTriggered
  | Compiled CompileOutcome
