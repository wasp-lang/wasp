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

-- | Watchers are expected to start by compiling the project.
startingWatcherStatus :: WatcherStatus
startingWatcherStatus = Compiling
