import react from "@vitejs/plugin-react";
import {
  detectServerImports,
  envFile,
  typescriptCheck,
  validateEnv,
  type WaspPluginOptions,
} from "@wasp/lib-client/node/vite";
import ssr from "@wasp/lib-vite-ssr";
import type { PluginOption } from "vite";
import type { GeneratedPluginConfig } from "../generatedPluginConfig.js";
import { virtualUserModules } from "./virtualUserModules.js";
import { virtualWaspModules } from "./virtualWaspModules.js";
import { waspConfig } from "./waspConfig.js";

/** What Wasp generates from the app for the Vite plugin. */
export type GeneratedPluginInput = {
  config: GeneratedPluginConfig;
  /** Absolute path of the dir with the generated virtual files (e.g. `routes.tsx`). */
  virtualFilesDir: string;
};

/** Makes the Vite plugin every Wasp app needs. */
export function makeWaspPlugin(
  { config: generatedPluginConfig, virtualFilesDir }: GeneratedPluginInput,
  options?: WaspPluginOptions,
): PluginOption {
  return [
    /**
     * Plugins running before core plugins (enforce: 'pre').
     */
    // The `wasp:config` plugin must come first because
    // other plugins may depend on its configuration.
    waspConfig(generatedPluginConfig),
    virtualUserModules(generatedPluginConfig.virtualUserModules),
    virtualWaspModules(
      [
        generatedPluginConfig.clientEntryPointPath,
        generatedPluginConfig.routesEntryPointPath,
        generatedPluginConfig.ssrEntryPointPath,
      ],
      virtualFilesDir,
    ),
    envFile(generatedPluginConfig.clientEnvFileName),
    detectServerImports(generatedPluginConfig.srcDir),
    /**
     * Plugins running after core Vite plugins.
     */
    typescriptCheck({ srcTsConfigPath: generatedPluginConfig.srcTsConfigPath }),
    validateEnv(generatedPluginConfig.clientEnvSchemaValidationModulePath),
    react(options?.reactOptions),
    ssr({
      clientEntrySrc: generatedPluginConfig.clientEntryPointPath,
      ssrEntrySrc: generatedPluginConfig.ssrEntryPointPath,
      ssrPaths: generatedPluginConfig.ssrPaths,
      spaFallbackFile: generatedPluginConfig.spaFallbackFile,
    }),
  ];
}
