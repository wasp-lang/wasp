{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.ProjectLock.Data
  ( ProjectLockData (..),
    WatcherStatus (..),
    startingWatcherStatus,
    WaspProcessId,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)

type WaspProcessId = Integer

-- | Information for the other processes that find the project locked.
data ProjectLockData = ProjectLockData
  { pid :: WaspProcessId,
    watcherStatus :: Maybe WatcherStatus
  }
  deriving (Generic, FromJSON, ToJSON)

data WatcherStatus = Compiling | UpToDate | CompilationFailed
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

-- | The first thing a watcher does is compile the project, so it starts out
-- as 'Compiling'.
startingWatcherStatus :: WatcherStatus
startingWatcherStatus = Compiling
