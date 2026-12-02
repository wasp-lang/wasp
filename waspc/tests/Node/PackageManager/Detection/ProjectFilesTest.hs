module Node.PackageManager.Detection.ProjectFilesTest where

import Control.Monad (forM_, (>=>))
import Data.Maybe (fromJust)
import Data.Text (Text)
import qualified Data.Text.IO as T
import NeatInterpolation (trimming)
import StrongPath (Abs, Dir, Path', Rel, reldir, relfile, (</>))
import qualified StrongPath as SP
import System.Directory (canonicalizePath, createDirectoryIfMissing)
import qualified System.FilePath as FP
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..))
import Wasp.Node.PackageManager.Detection.ProjectFiles (detectPackageManagerFromProjectFiles)
import Wasp.Node.PackageManager.PackageManager (PackageManager (..))
import Wasp.Project.Common (WaspProjectDir)

{- HLINT ignore spec_Node_PackageManager_Detection_ProjectFiles "Avoid npm and npx" -}

spec_Node_PackageManager_Detection_ProjectFiles :: Spec
spec_Node_PackageManager_Detection_ProjectFiles = do
  describe "detectPackageManagerFromProjectFiles" $ do
    it "finds nothing in an empty project" $
      withProject [reldir|.|] [] $ \_ waspProjectDir ->
        detectPackageManagerFromProjectFiles waspProjectDir `shouldReturn` foundNothing

    describe "in the Wasp project directory" $ do
      it "detects the packageManager field"
        $ withProject
          [reldir|.|]
          [ "package.json" ~> [trimming|{ "packageManager": "pnpm@10.20.0" }|]
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (PackageManagerField $ waspProjectDir </> [relfile|package.json|])

      it "detects the devEngines field"
        $ withProject
          [reldir|.|]
          [ "package.json" ~> [trimming|{ "devEngines": { "packageManager": { "name": "bun" } } }|]
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Bun (DevEnginesField $ waspProjectDir </> [relfile|package.json|])

      it "takes the first devEngines alternative as the project's preference"
        $ withProject
          [reldir|.|]
          [ "package.json" ~> [trimming|{ "devEngines": { "packageManager": [{ "name": "yarn" }, { "name": "npm" }] } }|],
            "package-lock.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Yarn (DevEnginesField $ waspProjectDir </> [relfile|package.json|])

      it "detects the pnpm lockfile"
        $ withProject
          [reldir|.|]
          [ "pnpm-lock.yaml" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|pnpm-lock.yaml|])

      it "detects the yarn lockfile"
        $ withProject
          [reldir|.|]
          [ "yarn.lock" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Yarn (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|yarn.lock|])

      it "detects the bun lockfile"
        $ withProject
          [reldir|.|]
          [ "bun.lock" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Bun (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|bun.lock|])

      it "detects the npm lockfile"
        $ withProject
          [reldir|.|]
          [ "package-lock.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Npm (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|package-lock.json|])

      it "detects install metadata"
        $ withProject
          [reldir|.|]
          [ "node_modules/.modules.yaml" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (InstallMetadata $ waspProjectDir </> [relfile|node_modules/.modules.yaml|])

      it "detects Yarn 1's install metadata"
        $ withProject
          [reldir|.|]
          [ "node_modules/.yarn-integrity" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Yarn (InstallMetadata $ waspProjectDir </> [relfile|node_modules/.yarn-integrity|])

      it "prefers the packageManager field over the devEngines field"
        $ withProject
          [reldir|.|]
          [ "package.json"
              ~> [trimming|
                {
                  "devEngines": { "packageManager": { "name": "bun" } },
                  "packageManager": "pnpm@10.20.0"
                }
              |]
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (PackageManagerField $ waspProjectDir </> [relfile|package.json|])

      it "prefers the devEngines field over the lockfile"
        $ withProject
          [reldir|.|]
          [ "package.json" ~> [trimming|{ "devEngines": { "packageManager": { "name": "bun" } } }|],
            "package-lock.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Bun (DevEnginesField $ waspProjectDir </> [relfile|package.json|])

      it "prefers pnpm-lock.yaml over package-lock.json"
        $ withProject
          [reldir|.|]
          [ "package-lock.json" ~> "{}",
            "pnpm-lock.yaml" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|pnpm-lock.yaml|])

      it "prefers the lockfile over install metadata"
        $ withProject
          [reldir|.|]
          [ "node_modules/.modules.yaml" ~> "",
            "package-lock.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Npm (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|package-lock.json|])

      it "ignores an invalid package.json"
        $ withProject
          [reldir|.|]
          [ "package.json" ~> "{ not json",
            "bun.lock" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Bun (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|bun.lock|])

      it "ignores the whole package.json when one of its fields is wrongly typed"
        $ withProject
          [reldir|.|]
          [ "package.json" ~> [trimming|{ "packageManager": "pnpm@10.20.0", "devEngines": { "packageManager": "pnpm" } }|],
            "package-lock.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Npm (LockfileOrWorkspaceFile $ waspProjectDir </> [relfile|package-lock.json|])

    describe "when a parent directory is a workspace root" $ do
      it "finds the pnpm workspace root's lockfile from a package"
        $ withProject
          [reldir|apps/web|]
          [ "pnpm-workspace.yaml" ~> "",
            "pnpm-lock.yaml" ~> "",
            "apps/web/package.json" ~> "{}"
          ]
        $ \repositoryRoot waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (LockfileOrWorkspaceFile $ repositoryRoot </> [relfile|pnpm-lock.yaml|])

      it "finds the npm workspace root's lockfile from a package"
        $ withProject
          [reldir|apps/web|]
          [ "package.json" ~> [trimming|{ "workspaces": ["apps/*"] }|],
            "package-lock.json" ~> "{}",
            "apps/web/package.json" ~> "{}"
          ]
        $ \repositoryRoot waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Npm (LockfileOrWorkspaceFile $ repositoryRoot </> [relfile|package-lock.json|])

      it "finds the workspace root declared with the object form"
        $ withProject
          [reldir|apps/web|]
          [ "package.json" ~> [trimming|{ "workspaces": { "packages": ["apps/*"] } }|],
            "bun.lock" ~> "",
            "apps/web/package.json" ~> "{}"
          ]
        $ \repositoryRoot waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Bun (LockfileOrWorkspaceFile $ repositoryRoot </> [relfile|bun.lock|])

      it "finds the workspace root declared with empty workspaces"
        $ withProject
          [reldir|apps/web|]
          [ "package.json" ~> [trimming|{ "workspaces": [] }|],
            "package-lock.json" ~> "{}",
            "apps/web/package.json" ~> "{}"
          ]
        $ \repositoryRoot waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Npm (LockfileOrWorkspaceFile $ repositoryRoot </> [relfile|package-lock.json|])

      it "keeps going up when a workspace root has no package manager markers"
        $ withProject
          [reldir|nested/apps/web|]
          [ "pnpm-workspace.yaml" ~> "",
            "pnpm-lock.yaml" ~> "",
            "nested/package.json" ~> [trimming|{ "workspaces": ["apps/*"] }|],
            "nested/apps/web/package.json" ~> "{}"
          ]
        $ \repositoryRoot waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (LockfileOrWorkspaceFile $ repositoryRoot </> [relfile|pnpm-lock.yaml|])

      it "lets the nearest project win"
        $ withProject
          [reldir|apps/web|]
          [ "pnpm-workspace.yaml" ~> "",
            "apps/web/package-lock.json" ~> "{}"
          ]
        $ \repositoryRoot waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Npm (LockfileOrWorkspaceFile $ repositoryRoot </> [relfile|apps/web/package-lock.json|])

      it "ignores a lockfile in a parent directory that isn't a workspace root"
        $ withProject
          [reldir|apps/web|]
          [ "package.json" ~> "{}",
            "package-lock.json" ~> "{}",
            "apps/web/package.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir `shouldReturn` foundNothing

      it "ignores the packageManager field in a parent directory that isn't a workspace root"
        $ withProject
          [reldir|apps/web|]
          [ "package.json" ~> [trimming|{ "packageManager": "pnpm@10.20.0" }|],
            "apps/web/package.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir `shouldReturn` foundNothing

      it "ignores an invalid package.json in a workspace root"
        $ withProject
          [reldir|apps/web|]
          [ "pnpm-workspace.yaml" ~> "",
            "pnpm-lock.yaml" ~> "",
            "package.json" ~> "{ not json",
            "apps/web/package.json" ~> "{}"
          ]
        $ \repositoryRoot waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir
            `shouldReturn` found Pnpm (LockfileOrWorkspaceFile $ repositoryRoot </> [relfile|pnpm-lock.yaml|])

      it "ignores an invalid package.json in a parent directory"
        $ withProject
          [reldir|apps/web|]
          [ "package.json" ~> "{ not json",
            "apps/web/package.json" ~> "{}"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir `shouldReturn` foundNothing

      it "stops at the repository root"
        $ withProject
          [reldir|repo|]
          [ "pnpm-workspace.yaml" ~> "",
            "pnpm-lock.yaml" ~> "",
            "repo/.git/HEAD" ~> ""
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir `shouldReturn` foundNothing

      it "treats a .git file, as in git worktrees, as the repository root"
        $ withProject
          [reldir|worktree|]
          [ "pnpm-workspace.yaml" ~> "",
            "pnpm-lock.yaml" ~> "",
            "worktree/.git" ~> "gitdir: /somewhere/else"
          ]
        $ \_ waspProjectDir ->
          detectPackageManagerFromProjectFiles waspProjectDir `shouldReturn` foundNothing
  where
    found packageManager source = Just $ Detection packageManager source
    foundNothing = Nothing

data RepositoryRootDir

-- | A file in the repository, relative to the repository root, with its contents.
(~>) :: FilePath -> Text -> (FilePath, Text)
(~>) = (,)

-- | Runs a check against a temporary git repository made of the given files,
-- with the Wasp project in the given directory.
withProject ::
  Path' (Rel RepositoryRootDir) (Dir WaspProjectDir) ->
  [(FilePath, Text)] ->
  (Path' Abs (Dir RepositoryRootDir) -> Path' Abs (Dir WaspProjectDir) -> IO ()) ->
  IO ()
withProject waspProjectDirInRepository files check =
  withSystemTempDirectory "wasp-package-manager" $
    canonicalizePath >=> \tempDir -> do
      let repositoryRoot = fromJust $ SP.parseAbsDir tempDir
      let waspProjectDir = repositoryRoot </> waspProjectDirInRepository
      createDirectoryIfMissing True $ SP.fromAbsDir waspProjectDir
      forM_ ((".git/HEAD", "") : files) $ \(file, content) -> do
        createDirectoryIfMissing True $ FP.takeDirectory $ tempDir FP.</> file
        T.writeFile (tempDir FP.</> file) content
      check repositoryRoot waspProjectDir
