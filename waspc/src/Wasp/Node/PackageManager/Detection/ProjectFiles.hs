module Wasp.Node.PackageManager.Detection.ProjectFiles
  ( detectPackageManagerFromProjectFiles,
  )
where

import Control.Monad.Extra (findM, firstJustM, ifM, (||^))
import Data.Aeson (Value)
import Data.Foldable (asum)
import StrongPath (Abs, Dir, File', Path', Rel, relfile, (</>))
import qualified StrongPath as SP
import System.Directory (doesPathExist)
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..), ProjectRootDir)
import Wasp.Node.PackageManager.Detection.PackageJson (hasWorkspacesField, parseDevEnginesField, parsePackageManagerField, readPackageJsonIfValid)
import Wasp.Node.PackageManager.PackageManager (PackageManager (..))
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Util.IO (doesFileExist)

-- | Checks the Wasp project directory, and then its parent directories that
-- are workspace roots.
detectPackageManagerFromProjectFiles :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe Detection)
detectPackageManagerFromProjectFiles waspProjectDir =
  firstJustM id [detectInWaspProjectDir, detectInParentWorkspaceRoots]
  where
    detectInWaspProjectDir = readPackageJsonIfValid projectRootDir >>= detectInDir projectRootDir
    detectInParentWorkspaceRoots = getParentDirsUpToRepositoryRoot projectRootDir >>= firstJustM detectInWorkspaceRoot

    projectRootDir :: Path' Abs (Dir ProjectRootDir)
    projectRootDir = SP.castDir waspProjectDir

-- | Stops at the root dir (`/`) or at the git repository root dir.
getParentDirsUpToRepositoryRoot :: Path' Abs (Dir ProjectRootDir) -> IO [Path' Abs (Dir ProjectRootDir)]
getParentDirsUpToRepositoryRoot dir =
  ifM
    (pure isRootDir ||^ isRepositoryRoot dir)
    (return [])
    ((parentDir :) <$> getParentDirsUpToRepositoryRoot parentDir)
  where
    isRootDir = dir == parentDir
    -- @.git@ is a directory in a normal clone and a file in a git worktree.
    isRepositoryRoot = doesPathExist . SP.fromAbsFile . (</> [relfile|.git|])

    parentDir = SP.parent dir

detectInWorkspaceRoot :: Path' Abs (Dir ProjectRootDir) -> IO (Maybe Detection)
detectInWorkspaceRoot dir = do
  packageJson <- readPackageJsonIfValid dir
  ifM (isWorkspaceRoot packageJson) (detectInDir dir packageJson) (return Nothing)
  where
    isWorkspaceRoot packageJson =
      pure (maybe False hasWorkspacesField packageJson)
        ||^ doesFileExist (dir </> [relfile|pnpm-workspace.yaml|])

detectInDir :: Path' Abs (Dir ProjectRootDir) -> Maybe Value -> IO (Maybe Detection)
detectInDir projectDir packageJson =
  firstJustM
    id
    [ return $ packageJson >>= detectFromPackageJson (projectDir </> [relfile|package.json|]),
      detectFromMarkerFiles LockfileOrWorkspaceFile lockfilesAndWorkspaceFiles projectDir,
      detectFromMarkerFiles InstallMetadata installMetadataFiles projectDir
    ]

detectFromPackageJson :: Path' Abs File' -> Value -> Maybe Detection
detectFromPackageJson packageJsonPath packageJson =
  asum
    [ (`Detection` PackageManagerField packageJsonPath) <$> parsePackageManagerField packageJson,
      (`Detection` DevEnginesField packageJsonPath) <$> parseDevEnginesField packageJson
    ]

-- | A file whose presence in a project root tells which package manager
-- the project uses.
data MarkerFile = MarkerFile
  { path :: Path' (Rel ProjectRootDir) File',
    packageManager :: PackageManager
  }

detectFromMarkerFiles ::
  (Path' Abs File' -> DetectionSource) ->
  [MarkerFile] ->
  Path' Abs (Dir ProjectRootDir) ->
  IO (Maybe Detection)
detectFromMarkerFiles toSource markerFiles dir =
  fmap toDetection <$> findM (doesFileExist . absMarkerFilePath) markerFiles
  where
    absMarkerFilePath markerFile = dir </> markerFile.path
    toDetection markerFile = Detection markerFile.packageManager (toSource $ absMarkerFilePath markerFile)

-- | Committed files, so they work on a fresh clone.
-- When several exist, the first one wins.
lockfilesAndWorkspaceFiles :: [MarkerFile]
lockfilesAndWorkspaceFiles =
  [ MarkerFile [relfile|pnpm-lock.yaml|] Pnpm,
    MarkerFile [relfile|pnpm-workspace.yaml|] Pnpm,
    MarkerFile [relfile|yarn.lock|] Yarn,
    MarkerFile [relfile|.yarnrc.yml|] Yarn,
    MarkerFile [relfile|bun.lock|] Bun,
    MarkerFile [relfile|bun.lockb|] Bun,
    MarkerFile [relfile|package-lock.json|] Npm,
    MarkerFile [relfile|npm-shrinkwrap.json|] Npm
  ]

-- | Files the package manager writes while installing.
installMetadataFiles :: [MarkerFile]
installMetadataFiles =
  [ MarkerFile [relfile|node_modules/.modules.yaml|] Pnpm,
    MarkerFile [relfile|node_modules/.yarn-state.yml|] Yarn,
    MarkerFile [relfile|node_modules/.yarn-integrity|] Yarn,
    MarkerFile [relfile|.pnp.cjs|] Yarn,
    MarkerFile [relfile|node_modules/.package-lock.json|] Npm
  ]
