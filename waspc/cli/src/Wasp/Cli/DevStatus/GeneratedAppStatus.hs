{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.GeneratedAppStatus
  ( GeneratedAppStatus (..),
    startingGeneratedAppStatus,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)

data GeneratedAppStatus
  = Compiling
  | UpToDate
  | CompilationFailed
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

startingGeneratedAppStatus :: GeneratedAppStatus
startingGeneratedAppStatus = Compiling
