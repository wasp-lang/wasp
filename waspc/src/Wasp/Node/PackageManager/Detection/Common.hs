module Wasp.Node.PackageManager.Detection.Common
  ( Detection (..),
    DetectionSource (..),
  )
where

import StrongPath (Abs, File', Path')
import Wasp.Node.PackageManager.PackageManager (PackageManager)

data Detection = Detection
  { packageManager :: PackageManager,
    source :: DetectionSource
  }
  deriving (Eq, Show)

-- | What told us which package manager to use.
data DetectionSource
  = PackageManagerField (Path' Abs File')
  | DevEnginesField (Path' Abs File')
  | ConfigFile (Path' Abs File')
  | Lockfile (Path' Abs File')
  | InstallMetadata (Path' Abs File')
  | UserAgent
  deriving (Eq, Show)
