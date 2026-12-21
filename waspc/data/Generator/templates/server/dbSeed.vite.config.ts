{{={= =}=}}
import { makeDbSeedViteConfig } from "@wasp/lib-client/node/vite";

export default makeDbSeedViteConfig({
  configFilePath: "{= vitePluginConfigPath =}",
  entryPath: "{= serverRootDir =}src/dbSeedEntry.ts",
  outDir: "{= serverRootDir =}bundle",
});
