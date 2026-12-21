import react, { type Options as ReactOptions } from "@vitejs/plugin-react";
import type { PluginOption } from "vite";
import { readWaspVitePluginConfig } from "../readWaspVitePluginConfig.js";
import { detectServerImports } from "./detectServerImports.js";
import { devRestart } from "./devRestart.js";
import { envFile } from "./envFile.js";
import { waspNitro } from "./nitro.js";
import { typescriptCheck } from "./typescriptCheck.js";
import { validateEnv } from "./validateEnv.js";
import { virtualUserModules } from "./virtualUserModules.js";
import { virtualWaspModules } from "./virtualWaspModules.js";
import { waspConfig } from "./waspConfig.js";

export interface WaspPluginOptions {
  reactOptions?: ReactOptions;
}

export function makeWaspPlugin(
  configFilePath: string,
  virtualFilesAbsDir: string,
  options?: WaspPluginOptions,
): PluginOption {
  const config = readWaspVitePluginConfig(configFilePath);

  return [
    /**
     * Plugins running before core plugins (enforce: 'pre').
     */
    // The `wasp:config` plugin must come first because
    // other plugins may depend on its configuration.
    waspConfig(config),
    virtualUserModules({
      client: config.virtualUserModuleMap,
      server: config.server.virtualUserModuleMap,
    }),
    virtualWaspModules(
      Object.values(config.virtualWaspModuleIds),
      virtualFilesAbsDir,
    ),
    envFile(config.env.fileName),
    detectServerImports(config.srcDir),
    devRestart([configFilePath, ...config.server.devRestartFilePaths]),
    /**
     * Plugins running after core Vite plugins.
     */
    typescriptCheck({ serverRootDir: config.server.rootDir }),
    validateEnv(config.env.schemaValidationModulePath),
    react(options?.reactOptions),
    waspNitro(config),
  ];
}
