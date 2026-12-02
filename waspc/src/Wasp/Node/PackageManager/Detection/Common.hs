module Wasp.Node.PackageManager.Detection.Common
  ( Detection (..),
    DetectionSource (..),
    ProjectRootDir,
  )
where

import StrongPath (Abs, File', Path')
import Wasp.Node.PackageManager.PackageManager (PackageManager)

-- | A directory that can be the root of a Node project, the directory package
-- management operates from. For a standalone package this is the package's
-- own directory. For a package inside a monorepo it is the workspace root.
data ProjectRootDir

data Detection = Detection
  { packageManager :: PackageManager,
    source :: DetectionSource
  }
  deriving (Eq, Show)

-- | What told us which package manager to use.
data DetectionSource
  = PackageManagerField (Path' Abs File')
  | DevEnginesField (Path' Abs File')
  | LockfileOrWorkspaceFile (Path' Abs File')
  | InstallMetadata (Path' Abs File')
  | UserAgent
  deriving (Eq, Show)
