module Tests.SnapshotTests.WaspBuildSnapshotTest (waspBuildSnapshotTest) where

import Control.Monad.Reader (asks)
import Data.Text qualified as T
import NeatInterpolation (trimming)
import ShellCommands
  ( ShellCommand,
    ShellCommandBuilder,
    WaspProjectContext (),
    buildAndRemoveWaspProjectDockerImage,
    createSnapshotWaspProjectFromMinimalStarter,
    executePackageBinary,
    inSnapshotWaspProjectDir,
    setWaspDbToPSQL,
    waspCliBuild,
    writeToFile,
  )
import ShellCommands qualified as WaspProjectContext
import SnapshotTest (SnapshotTest, makeSnapshotTest)
import StrongPath (relfile, (</>))
import StrongPath qualified as SP
import StrongPath.FilePath qualified as FP
import Wasp.Project.Common (WaspProjectDir)

waspBuildSnapshotTest :: SnapshotTest
waspBuildSnapshotTest =
  makeSnapshotTest
    "wasp-build"
    [ createSnapshotWaspProjectFromMinimalStarter,
      inSnapshotWaspProjectDir
        [ setWaspDbToPSQL,
          waspCliBuild,
          buildAndRemoveWaspProjectDockerImage,
          wrapViteConfigForDeterministicBuild,
          viteBuild
        ]
    ]

-- | Renames the generated vite.config.ts and wraps it with a config that adds
-- deterministic build options (no minification, no hashes, externalized deps,
-- no pnpm store dirs in module paths), so the snapshot output is stable and
-- easy to diff.
wrapViteConfigForDeterministicBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
wrapViteConfigForDeterministicBuild = do
  waspProjectDir <- asks (.waspProjectDir)

  writeToFile
    (waspProjectDir </> wrapperViteFile)
    [trimming|
      import { mergeConfig, type Plugin } from "vite";
      import originalConfig from "${importOriginalFromMain}";

      export default mergeConfig(originalConfig, {
        plugins: [externalizeNodeModules(), omitPackageManagerStoreDirs()],
        build: {
          // Keep output readable for easier snapshot diffing.
          minify: false,
          rollupOptions: {
            output: {
              // Strip content hashes for deterministic filenames across runs.
              entryFileNames: "assets/[name].js",
              chunkFileNames: "assets/[name].js",
              assetFileNames: "assets/[name].[ext]",
            },
          },
        },
      });

      // Externalize most JS dependencies to keep snapshot diffs small.
      function externalizeNodeModules(): Plugin {
        return {
          name: "externalize-node-modules",
          apply: "build",
          enforce: "pre",
          async resolveId(source, importer, options) {
            if (!importer) return null;
            const resolved = await this.resolve(source, importer, {
              ...options,
              skipSelf: true,
            });
            // Let Vite process @wasp/client so its component CSS is included in the snapshot.
            if (resolved?.id.includes("/node_modules/@wasp/client/")) return null;
            if (resolved && resolved.id.includes("/node_modules/")) {
              // We externalize the module
              return { id: source, external: true };
            } else {
              // We let resolution proceed as normal
              return null;
            }
          },
        };
      }

      // pnpm keeps a package in a dir named after the versions of the package
      // and its peers. The bundler names the bundled modules by their paths.
      function omitPackageManagerStoreDirs(): Plugin {
        return {
          name: "omit-package-manager-store-dirs",
          apply: "build",
          renderChunk(code) {
            return {
              code: code.replaceAll(
                /node_modules\/\.pnpm\/[^/\s]+\/node_modules\//g,
                "node_modules/",
              ),
              map: null,
            };
          },
        };
      }
    |]
  where
    importOriginalFromMain :: T.Text
    importOriginalFromMain = T.pack $ "./" ++ FP.fromRelFile originalViteFile

viteBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
viteBuild =
  ("REACT_APP_API_URL=http://localhost:3001 " ++)
    <$> executePackageBinary "vite" ["build", "--config", FP.fromRelFile wrapperViteFile]

originalViteFile :: SP.Path' (SP.Rel WaspProjectDir) SP.File'
originalViteFile = [relfile|vite.config.ts|]

wrapperViteFile :: SP.Path' (SP.Rel WaspProjectDir) SP.File'
wrapperViteFile = [relfile|vite.config.wrapper.ts|]
