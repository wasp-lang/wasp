module Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    defaultPackageManager,
    supportedPackageManagers,
    packageManagerName,
    parsePackageManagerName,
  )
where

import Data.List (find)

data PackageManager = Npm | Pnpm | Yarn | Bun
  deriving (Eq, Show, Enum, Bounded)

-- | Used when nothing tells us which package manager the user wants, or when
-- they want one that isn't in 'supportedPackageManagers'.
defaultPackageManager :: PackageManager
defaultPackageManager = Npm

supportedPackageManagers :: [PackageManager]
supportedPackageManagers = [Npm]

{- HLINT ignore packageManagerName "Avoid npm and npx" -}

packageManagerName :: PackageManager -> String
packageManagerName = \case
  Npm -> "npm"
  Pnpm -> "pnpm"
  Yarn -> "yarn"
  Bun -> "bun"

parsePackageManagerName :: String -> Maybe PackageManager
parsePackageManagerName name = find ((== name) . packageManagerName) [minBound .. maxBound]
