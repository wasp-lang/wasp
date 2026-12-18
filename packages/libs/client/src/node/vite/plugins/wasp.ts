import react, { type Options as ReactOptions } from "@vitejs/plugin-react";
import ssr from "@wasp/lib-vite-ssr";
import type { PluginOption } from "vite";
import type { GeneratedViteConfig } from "../generatedViteConfig.js";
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

/** What Wasp generates from the app for the Vite plugin. */
export type GeneratedPluginInput = {
  config: GeneratedViteConfig;
  /** The dir with the generated virtual files (e.g. `routes.tsx`). */
  virtualFilesDir: string;
};

/** Makes the Vite plugin every Wasp app needs. */
export function makeWaspPlugin(
  { config, virtualFilesDir }: GeneratedPluginInput,
  options?: WaspPluginOptions,
): PluginOption {
  return [
    /**
     * Plugins running before core plugins (enforce: 'pre').
     */
    // The `wasp:config` plugin must come first because
    // other plugins may depend on its configuration.
    waspConfig(config),
    virtualUserModules(config.virtualUserModules),
    virtualWaspModules(
      [
        config.clientEntryPointPath,
        config.routesEntryPointPath,
        config.ssrEntryPointPath,
      ],
      virtualFilesDir,
    ),
    envFile(config.clientEnvFileName),
    detectServerImports(config.srcDir),
    /**
     * Plugins running after core Vite plugins.
     */
    typescriptCheck({ srcTsConfigPath: config.srcTsConfigPath }),
    validateEnv(config.clientEnvSchemaValidationModulePath),
    react(options?.reactOptions),
    ssr({
      clientEntrySrc: config.clientEntryPointPath,
      ssrEntrySrc: config.ssrEntryPointPath,
      ssrPaths: config.ssrPaths,
      spaFallbackFile: config.spaFallbackFile,
    }),
  ];
}
