module Wasp.Node.PackageManager.PackageManager
  ( PackageManager (..),
    ProjectRootDir,
    packageManagersByDetectionPriority,
    defaultPackageManager,
    supportedPackageManagers,
    parsePackageManagerExecutableName,
    npmPackageManager,
    pnpmPackageManager,
    yarnBerryPackageManager,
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
    executableName :: String,
    lockfiles :: [Path' (Rel ProjectRootDir) File'],
    -- | Only projects that use the package manager have these.
    configFiles :: [Path' (Rel ProjectRootDir) File'],
    -- | These have settings for installing packages, but also for something
    -- else, so a project can have them and use another package manager.
    sharedConfigFiles :: [Path' (Rel ProjectRootDir) File'],
    installMetadataFiles :: [Path' (Rel ProjectRootDir) File']
  }
  deriving (Eq, Show)

-- | When files of several package managers exist, the earlier one wins.
packageManagersByDetectionPriority :: [PackageManager]
packageManagersByDetectionPriority =
  [ pnpmPackageManager,
    yarnBerryPackageManager,
    bunPackageManager,
    npmPackageManager
  ]

-- | Used when nothing tells us which package manager the user wants.
defaultPackageManager :: PackageManager
defaultPackageManager = npmPackageManager

supportedPackageManagers :: [PackageManager]
supportedPackageManagers = [npmPackageManager, pnpmPackageManager, bunPackageManager]

parsePackageManagerExecutableName :: String -> Maybe PackageManager
parsePackageManagerExecutableName packageManagerExecutableName =
  find ((== packageManagerExecutableName) . (.executableName)) packageManagersByDetectionPriority

{- HLINT ignore npmPackageManager "Avoid npm and npx" -}

npmPackageManager :: PackageManager
npmPackageManager =
  PackageManager
    { name = "npm",
      executableName = "npm",
      lockfiles = [[relfile|package-lock.json|], [relfile|npm-shrinkwrap.json|]],
      configFiles = [],
      sharedConfigFiles = [],
      installMetadataFiles = [[relfile|node_modules/.package-lock.json|]]
    }

pnpmPackageManager :: PackageManager
pnpmPackageManager =
  PackageManager
    { name = "pnpm",
      executableName = "pnpm",
      lockfiles = [[relfile|pnpm-lock.yaml|]],
      configFiles = [[relfile|pnpm-workspace.yaml|]],
      sharedConfigFiles = [],
      installMetadataFiles = [[relfile|node_modules/.modules.yaml|]]
    }

-- | Currently, we only support Yarn Berry (Yarn 2 and later).
-- Yarn Classic (Yarn 1) goes by the same name and lockfile,
-- so sometimes Wasp can mistake it for Yarn Berry.
yarnBerryPackageManager :: PackageManager
yarnBerryPackageManager =
  PackageManager
    { name = "Yarn Berry",
      executableName = "yarn",
      lockfiles = [[relfile|yarn.lock|]],
      configFiles = [[relfile|.yarnrc.yml|]],
      sharedConfigFiles = [],
      installMetadataFiles =
        [ [relfile|node_modules/.yarn-state.yml|],
          [relfile|node_modules/.yarn-integrity|],
          [relfile|.pnp.cjs|]
        ]
    }

bunPackageManager :: PackageManager
bunPackageManager =
  PackageManager
    { name = "Bun",
      executableName = "bun",
      lockfiles = [[relfile|bun.lock|], [relfile|bun.lockb|]],
      configFiles = [],
      sharedConfigFiles = [[relfile|bunfig.toml|]],
      installMetadataFiles = []
    }
