{-- This module describes the `PackageManager` public API --}
module Wasp.Node.PackageManager
  ( module Wasp.Node.PackageManager.PackageManager,
    module Wasp.Node.PackageManager.Detection,
    module Wasp.Node.PackageManager.Command,
  )
where

import Wasp.Node.PackageManager.Command
  ( DependencyType (..),
    PackageManagerCommand (..),
    makeAddPackagesCommand,
    makeInstallCommand,
    makeLockedInstallCommand,
    makeRunScriptCommand,
    showPackageManagerCommand,
  )
import Wasp.Node.PackageManager.Detection
  ( UnsupportedPackageManager,
    detectInvokingPackageManager,
    detectProjectPackageManager,
    getUnsupportedPackageManagerErrorMessage,
  )
import Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    bunPackageManager,
    defaultPackageManager,
    npmPackageManager,
    pnpmPackageManager,
    yarnBerryPackageManager,
  )
