import type { UserConfig } from "vite";
import { virtualUserModules } from "./plugins/virtualUserModules.js";
import { readWaspVitePluginConfig } from "./readWaspVitePluginConfig.js";

/**
 * Bundles the script that seeds the database. It imports the user's server code
 * and the SDK, which Node.js can't run directly.
 *
 * Paths are relative to the Wasp project directory, which is where Vite runs.
 */
export function makeDbSeedViteConfig({
  configFilePath,
  entryPath,
  outDir,
}: {
  configFilePath: string;
  entryPath: string;
  outDir: string;
}): UserConfig {
  const { virtualUserModuleMap } = readWaspVitePluginConfig(
    configFilePath,
  ).server;

  return {
    publicDir: false,
    plugins: [
      virtualUserModules({
        client: virtualUserModuleMap,
        server: virtualUserModuleMap,
      }),
    ],
    ssr: {
      // The SDK is a dependency, but its code needs bundling too.
      noExternal: ["wasp"],
    },
    build: {
      ssr: entryPath,
      outDir,
      emptyOutDir: true,
      minify: false,
      sourcemap: true,
      rolldownOptions: { output: { entryFileNames: "dbSeed.js" } },
    },
  };
}
