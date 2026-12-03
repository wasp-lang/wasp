{-- This module describes the `PackageManager` public API --}
module Wasp.Node.PackageManager
  ( module Wasp.Node.PackageManager.PackageManager,
    module Wasp.Node.PackageManager.Detection,
  )
where

import Wasp.Node.PackageManager.Detection
  ( UnsupportedPackageManager,
    detectInvokingPackageManager,
    detectProjectPackageManager,
    getUnsupportedPackageManagerErrorMessage,
  )
import Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    bunPackageManager,
    npmPackageManager,
    pnpmPackageManager,
    yarnPackageManager,
  )
