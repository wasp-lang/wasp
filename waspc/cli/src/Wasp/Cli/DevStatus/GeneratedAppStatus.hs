{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.GeneratedAppStatus
  ( GeneratedAppStatus (..),
    initialGeneratedAppStatus,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)

data GeneratedAppStatus
  = Compiling
  | UpToDate
  | CompilationFailed
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

initialGeneratedAppStatus :: GeneratedAppStatus
initialGeneratedAppStatus = Compiling
