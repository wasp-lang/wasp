{-- This module describes the `PackageManager` public API --}
module Wasp.Node.PackageManager
  ( module Wasp.Node.PackageManager.PackageManager,
    module Wasp.Node.PackageManager.Detection,
  )
where

import Wasp.Node.PackageManager.Detection
  ( DetectionWarning,
    detectInvokingPackageManager,
    detectProjectPackageManager,
  )
import Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    packageManagerName,
  )
