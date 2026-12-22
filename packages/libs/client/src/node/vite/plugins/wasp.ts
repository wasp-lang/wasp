import react, { type Options as ReactOptions } from "@vitejs/plugin-react";
import {
  prismaStudioDevTool,
  waspStudioDevTool,
} from "@wasp/lib-devtools/node";
import ssr from "@wasp/lib-vite-ssr";
import type { PluginOption } from "vite";
import type { WaspVitePluginConfig } from "../waspVitePluginConfig.js";
import { detectServerImports } from "./detectServerImports.js";
import { envFile } from "./envFile.js";
import { typescriptCheck } from "./typescriptCheck.js";
import { validateEnv } from "./validateEnv.js";
import { virtualUserModules } from "./virtualUserModules.js";
import { virtualWaspModules } from "./virtualWaspModules.js";
import { waspConfig } from "./waspConfig.js";

export interface WaspPluginOptions {
  reactOptions?: ReactOptions;
}

export function makeWaspPlugin(
  config: WaspVitePluginConfig,
  virtualFilesAbsDir: string,
  options?: WaspPluginOptions,
): PluginOption {
  return [
    /**
     * Plugins running before core plugins (enforce: 'pre').
     */
    // The `wasp:config` plugin must come first because
    // other plugins may depend on its configuration.
    waspConfig(config),
    virtualUserModules(config.virtualUserModuleMap),
    virtualWaspModules(
      Object.values(config.virtualWaspModuleIds),
      virtualFilesAbsDir,
    ),
    envFile(config.env.fileName),
    detectServerImports(config.srcDir),
    /**
     * Plugins running after core Vite plugins.
     */
    typescriptCheck({ srcTsConfigPath: config.srcTsConfigPath }),
    validateEnv(config.env.schemaValidationModulePath),
    react(options?.reactOptions),
    ssr({
      clientEntrySrc: config.virtualWaspModuleIds.clientEntry,
      ssrEntrySrc: config.virtualWaspModuleIds.ssrEntry,
      ssrPaths: config.prerender.paths,
      spaFallbackFile: config.prerender.spaFallbackFile,
    }),
    waspStudioDevTool(),
    prismaStudioDevTool(),
  ];
}
