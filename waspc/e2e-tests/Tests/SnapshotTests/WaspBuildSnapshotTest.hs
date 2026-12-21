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
          viteBuild,
          removeServerBuild
        ]
    ]

-- | Renames the generated vite.config.ts and wraps it with a config that adds
-- deterministic build options to the client (no minification, no hashes,
-- externalized deps), so the snapshot output is stable and easy to diff.
wrapViteConfigForDeterministicBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
wrapViteConfigForDeterministicBuild = do
  waspProjectDir <- asks (.waspProjectDir)

  writeToFile
    (waspProjectDir </> wrapperViteFile)
    [trimming|
      import { mergeConfig, type Plugin } from "vite";
      import originalConfig from "${importOriginalFromMain}";

      export default mergeConfig(originalConfig, {
        plugins: [externalizeNodeModules()],
        environments: {
          client: {
            build: {
              // Keep output readable for easier snapshot diffing.
              minify: false,
              rolldownOptions: {
                output: {
                  // Strip content hashes for deterministic filenames across runs.
                  entryFileNames: "_wasp/[name].js",
                  chunkFileNames: "_wasp/[name].js",
                  assetFileNames: "_wasp/[name].[ext]",
                },
              },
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
          applyToEnvironment: (environment) => environment.name === "client",
          async resolveId(source, importer, options) {
            if (!importer) return null;
            const resolved = await this.resolve(source, importer, {
              ...options,
              skipSelf: true,
            });
            // Let Vite process @wasp/lib-client so its component CSS is included in the snapshot.
            if (resolved?.id.includes("/node_modules/@wasp/lib-client/")) return null;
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
    |]
  where
    importOriginalFromMain :: T.Text
    importOriginalFromMain = T.pack $ "./" ++ FP.fromRelFile originalViteFile

{- HLINT ignore viteBuild "Avoid npm and npx" -}

viteBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
viteBuild =
  return $
    unwords
      [ "npx",
        "vite",
        "build",
        "--config",
        FP.fromRelFile wrapperViteFile
      ]

-- | The server's build has the code of all its dependencies, and its date.
removeServerBuild :: ShellCommandBuilder WaspProjectContext ShellCommand
removeServerBuild =
  return "rm -r .wasp/out/build/server .wasp/out/build/nitro.json .wasp/out/server/.nitro"

originalViteFile :: SP.Path' (SP.Rel WaspProjectDir) SP.File'
originalViteFile = [relfile|vite.config.ts|]

wrapperViteFile :: SP.Path' (SP.Rel WaspProjectDir) SP.File'
wrapperViteFile = [relfile|vite.config.wrapper.ts|]
