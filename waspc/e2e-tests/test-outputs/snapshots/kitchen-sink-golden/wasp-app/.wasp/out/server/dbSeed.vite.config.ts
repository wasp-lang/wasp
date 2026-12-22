import { makeDbSeedViteConfig } from "@wasp/lib-client/node/vite";

export default makeDbSeedViteConfig({
  configFilePath: ".wasp/out/sdk/wasp/client/vite/waspVitePluginConfig.json",
  entryPath: ".wasp/out/server/src/dbSeedEntry.ts",
  outDir: ".wasp/out/server/bundle",
});
