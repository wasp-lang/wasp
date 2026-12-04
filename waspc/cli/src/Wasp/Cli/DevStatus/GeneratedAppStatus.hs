{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.GeneratedAppStatus
  ( GeneratedAppStatus (..),
    startingGeneratedAppStatus,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)

data GeneratedAppStatus = Compiling | UpToDate | CompilationFailed
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

-- | The first thing a watcher does is compile the project, so it starts out
-- as 'Compiling'.
startingGeneratedAppStatus :: GeneratedAppStatus
startingGeneratedAppStatus = Compiling
