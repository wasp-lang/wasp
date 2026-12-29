{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus
  ( DevStatus (..),
    CompilationStatus (..),
    ClientStatus (..),
    ServerDevStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    withDevStatusReporting,
    readDevStatus,
  )
where

import Wasp.Cli.DevStatus.Internal
