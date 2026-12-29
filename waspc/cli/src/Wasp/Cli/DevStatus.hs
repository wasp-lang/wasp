{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus
  ( DevStatus (..),
    CompilationStatus (..),
    ClientStatus (..),
    ServerDevStatus (..),
    ServerState (..),
    DatabaseStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    withDevStatusReporting,
    readDevStatus,
  )
where

import Wasp.Cli.DevStatus.Internal
