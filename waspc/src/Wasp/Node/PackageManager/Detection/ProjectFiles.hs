module Wasp.Node.PackageManager.Detection.ProjectFiles
  ( detectPackageManagerFromProjectFiles,
  )
where

import Control.Monad.Extra (findM, firstJustM, ifM, (||^))
import Data.Foldable (asum)
import Data.Maybe (isJust)
import StrongPath (Abs, Dir, Dir', File, File', Path', Rel, relfile, (</>))
import qualified StrongPath as SP
import System.Directory (doesPathExist)
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..), ProjectRootDir)
import Wasp.Node.PackageManager.Detection.PackageJson
  ( packageManagerFromDevEnginesField,
    packageManagerFromPackageManagerField,
    readPackageJsonIfValid,
  )
import Wasp.Node.PackageManager.PackageManager (PackageManager (..))
import Wasp.Project.Common (WaspProjectDir, userPackageJsonInWaspProjectDir)
import Wasp.Util.IO (doesFileExist)

-- | Checks the Wasp project directory, and then its parent directories that
-- are workspace roots.
detectPackageManagerFromProjectFiles :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe Detection)
detectPackageManagerFromProjectFiles waspProjectDir =
  firstJustM id [detectInWaspProjectDir, detectInParentWorkspaceRoots]
  where
    detectInWaspProjectDir =
      readPackageJsonIfValid (waspProjectDir </> userPackageJsonInWaspProjectDir)
        >>= detectInProjectRoot (SP.castDir waspProjectDir)
    detectInParentWorkspaceRoots = getParentDirsUpToRepositoryRoot waspProjectDir >>= firstJustM detectInDirIfWorkspaceRoot

-- | Stops at the root dir (`/`) or at the git repository root dir.
getParentDirsUpToRepositoryRoot :: Path' Abs (Dir d) -> IO [Path' Abs Dir']
getParentDirsUpToRepositoryRoot dir =
  ifM
    (pure isRootDir ||^ isRepositoryRoot)
    (return [])
    ((parentDir :) <$> getParentDirsUpToRepositoryRoot parentDir)
  where
    isRootDir = SP.fromAbsDir dir == SP.fromAbsDir parentDir
    -- @.git@ is a directory in a normal clone and a file in a git worktree.
    isRepositoryRoot = doesPathExist $ SP.fromAbsFile $ dir </> [relfile|.git|]

    parentDir :: Path' Abs Dir'
    parentDir = SP.parent dir

data ParentDirPackageJsonFile

instance P.PackageJsonFile ParentDirPackageJsonFile

detectInDirIfWorkspaceRoot :: Path' Abs Dir' -> IO (Maybe Detection)
detectInDirIfWorkspaceRoot dir = do
  packageJson <- readPackageJsonIfValid (dir </> [relfile|package.json|] :: Path' Abs (File ParentDirPackageJsonFile))
  ifM (isWorkspaceRoot packageJson) (detectInProjectRoot (SP.castDir dir) packageJson) (return Nothing)
  where
    isWorkspaceRoot packageJson =
      pure (any (isJust . P.workspaces) packageJson)
        ||^ doesFileExist (dir </> [relfile|pnpm-workspace.yaml|])

detectInProjectRoot :: Path' Abs (Dir ProjectRootDir) -> Maybe P.PackageJson -> IO (Maybe Detection)
detectInProjectRoot projectRootDir packageJson =
  firstJustM
    id
    [ return $ packageJson >>= detectFromPackageJson (projectRootDir </> [relfile|package.json|]),
      detectFromMarkerFiles LockfileOrWorkspaceFile lockfilesAndWorkspaceFiles projectRootDir,
      detectFromMarkerFiles InstallMetadata installMetadataFiles projectRootDir
    ]

detectFromPackageJson :: Path' Abs File' -> P.PackageJson -> Maybe Detection
detectFromPackageJson packageJsonPath packageJson =
  asum
    [ (`Detection` PackageManagerField packageJsonPath) <$> packageManagerFromPackageManagerField packageJson,
      (`Detection` DevEnginesField packageJsonPath) <$> packageManagerFromDevEnginesField packageJson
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
detectFromMarkerFiles toSource markerFiles projectRootDir =
  fmap toDetection <$> findM (doesFileExist . absMarkerFilePath) markerFiles
  where
    absMarkerFilePath markerFile = projectRootDir </> markerFile.path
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
