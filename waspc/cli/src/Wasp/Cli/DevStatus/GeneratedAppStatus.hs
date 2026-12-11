{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.GeneratedAppStatus
  ( GeneratedAppStatus (..),
    CompileVersion (..),
    initialGeneratedAppStatus,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Wasp.Generator.ServerGenerator.ServerStatus (CompileStartTime)

data GeneratedAppStatus
  = Compiling
  | UpToDate CompileVersion
  | CompilationFailed
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data CompileVersion
  = InitialCompile
  | RecompiledAt CompileStartTime
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

initialGeneratedAppStatus :: GeneratedAppStatus
initialGeneratedAppStatus = Compiling
