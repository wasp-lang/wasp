import react, { type Options as ReactOptions } from "@vitejs/plugin-react";
import {
  getGeneratedAppDir,
  getSdkDir,
  importAliases,
} from "@wasp/sdk-core/node/sdk";
import ssr from "@wasp/vite-ssr";
import * as path from "node:path";
import type { PluginOption } from "vite";
import {
  getGeneratedViteDir,
  getVirtualFilesDir,
  readWaspVitePluginConfig,
} from "../waspVitePluginConfig.js";
import { detectServerImports } from "./detectServerImports.js";
import { envFile } from "./envFile.js";
import { externalWaspDependencies } from "./externalWaspDependencies.js";
import { typescriptCheck } from "./typescriptCheck.js";
import { validateEnv } from "./validateEnv.js";
import { virtualUserModules } from "./virtualUserModules.js";
import { virtualWaspModules } from "./virtualWaspModules.js";
import { waspConfig } from "./waspConfig.js";

export interface WaspPluginOptions {
  reactOptions?: ReactOptions;
}

/**
 * The Vite plugin every Wasp app needs. It reads what Wasp generated from the
 * app, so Vite has to run from the project dir.
 */
export function wasp(options?: WaspPluginOptions): PluginOption {
  const generatedAppDir = getGeneratedAppDir(process.cwd());
  const sdkDir = getSdkDir(generatedAppDir);
  const generatedViteDir = getGeneratedViteDir(sdkDir);
  const config = readWaspVitePluginConfig(generatedViteDir);

  return [
    /**
     * Plugins running before core plugins (enforce: 'pre').
     */
    // The `wasp:config` plugin must come first because
    // other plugins may depend on its configuration.
    waspConfig(config),
    // Must come before the plugins that resolve imports. Vite stops at the
    // first plugin that resolves one, so this one wouldn't see it.
    detectServerImports(config.srcDir),
    importAliases(path.resolve(config.srcTsConfigPath)),
    externalWaspDependencies(generatedAppDir),
    virtualUserModules(config.virtualUserModuleMap),
    virtualWaspModules(
      Object.values(config.virtualWaspModuleIds),
      getVirtualFilesDir(generatedViteDir),
    ),
    envFile(config.env.fileName),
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
  ];
}
