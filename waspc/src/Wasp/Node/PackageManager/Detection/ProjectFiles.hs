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
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..))
import Wasp.Node.PackageManager.Detection.PackageJson
  ( packageManagerFromDevEnginesField,
    packageManagerFromPackageManagerField,
    readPackageJsonIfValid,
  )
import Wasp.Node.PackageManager.PackageManager (PackageManager (..), ProjectRootDir, packageManagersByDetectionPriority)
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
      detectFromFiles ConfigFile (.configFiles) projectRootDir,
      detectFromFiles Lockfile (.lockfiles) projectRootDir,
      detectFromFiles InstallMetadata (.installMetadataFiles) projectRootDir
    ]

detectFromPackageJson :: Path' Abs File' -> P.PackageJson -> Maybe Detection
detectFromPackageJson packageJsonPath packageJson =
  asum
    [ (`Detection` PackageManagerField packageJsonPath) <$> packageManagerFromPackageManagerField packageJson,
      (`Detection` DevEnginesField packageJsonPath) <$> packageManagerFromDevEnginesField packageJson
    ]

detectFromFiles ::
  (Path' Abs File' -> DetectionSource) ->
  (PackageManager -> [Path' (Rel ProjectRootDir) File']) ->
  Path' Abs (Dir ProjectRootDir) ->
  IO (Maybe Detection)
detectFromFiles toSource getFiles projectRootDir =
  firstJustM detectFromFilesOf packageManagersByDetectionPriority
  where
    detectFromFilesOf packageManager =
      fmap (Detection packageManager . toSource)
        <$> findM doesFileExist ((projectRootDir </>) <$> getFiles packageManager)
