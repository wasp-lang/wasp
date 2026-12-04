module Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    ProjectRootDir,
    packageManagersByDetectionPriority,
    defaultPackageManager,
    supportedPackageManagers,
    parsePackageManagerName,
    npmPackageManager,
    pnpmPackageManager,
    yarnPackageManager,
    bunPackageManager,
  )
where

import Data.List (find)
import StrongPath (File', Path', Rel, relfile)

-- | A directory that can be the root of a Node project, the directory package
-- management operates from. For a standalone package this is the package's
-- own directory. For a package inside a monorepo it is the workspace root.
data ProjectRootDir

-- | Wasp detects a package manager by the files listed here.
data PackageManager = PackageManager
  { name :: String,
    lockfiles :: [Path' (Rel ProjectRootDir) File'],
    configFiles :: [Path' (Rel ProjectRootDir) File'],
    installMetadataFiles :: [Path' (Rel ProjectRootDir) File']
  }
  deriving (Eq, Show)

-- | When files of several package managers exist, the earlier one wins.
packageManagersByDetectionPriority :: [PackageManager]
packageManagersByDetectionPriority =
  [ pnpmPackageManager,
    yarnPackageManager,
    bunPackageManager,
    npmPackageManager
  ]

-- | Used when nothing tells us which package manager the user wants.
defaultPackageManager :: PackageManager
defaultPackageManager = npmPackageManager

supportedPackageManagers :: [PackageManager]
supportedPackageManagers = [npmPackageManager, pnpmPackageManager, bunPackageManager]

parsePackageManagerName :: String -> Maybe PackageManager
parsePackageManagerName packageManagerName =
  find ((== packageManagerName) . (.name)) packageManagersByDetectionPriority

{- HLINT ignore npmPackageManager "Avoid npm and npx" -}

npmPackageManager :: PackageManager
npmPackageManager =
  PackageManager
    { name = "npm",
      lockfiles = [[relfile|package-lock.json|], [relfile|npm-shrinkwrap.json|]],
      configFiles = [],
      installMetadataFiles = [[relfile|node_modules/.package-lock.json|]]
    }

pnpmPackageManager :: PackageManager
pnpmPackageManager =
  PackageManager
    { name = "pnpm",
      lockfiles = [[relfile|pnpm-lock.yaml|]],
      configFiles = [[relfile|pnpm-workspace.yaml|]],
      installMetadataFiles = [[relfile|node_modules/.modules.yaml|]]
    }

yarnPackageManager :: PackageManager
yarnPackageManager =
  PackageManager
    { name = "yarn",
      lockfiles = [[relfile|yarn.lock|]],
      configFiles = [[relfile|.yarnrc.yml|]],
      installMetadataFiles =
        [ [relfile|node_modules/.yarn-state.yml|],
          [relfile|node_modules/.yarn-integrity|],
          [relfile|.pnp.cjs|]
        ]
    }

bunPackageManager :: PackageManager
bunPackageManager =
  PackageManager
    { name = "bun",
      lockfiles = [[relfile|bun.lock|], [relfile|bun.lockb|]],
      configFiles = [],
      installMetadataFiles = []
    }
