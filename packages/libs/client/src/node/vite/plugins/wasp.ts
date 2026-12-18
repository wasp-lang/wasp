import react, { type Options as ReactOptions } from "@vitejs/plugin-react";
import ssr from "@wasp/lib-vite-ssr";
import type { PluginOption } from "vite";
import type { ClientApp } from "../clientApp.js";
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

/**
 * Makes the Vite plugin every Wasp app needs.
 *
 * @param virtualFilesDir Absolute path of the dir with the file of each entry point (e.g. `routes.tsx`).
 */
export function makeWaspPlugin(
  clientApp: ClientApp,
  virtualFilesDir: string,
  options?: WaspPluginOptions,
): PluginOption {
  return [
    /**
     * Plugins running before core plugins (enforce: 'pre').
     */
    // The `wasp:config` plugin must come first because
    // other plugins may depend on its configuration.
    waspConfig(clientApp),
    virtualUserModules(clientApp.virtualUserModules),
    virtualWaspModules(Object.values(clientApp.entryPoints), virtualFilesDir),
    envFile(clientApp.env.fileName),
    detectServerImports(clientApp.srcDir),
    /**
     * Plugins running after core Vite plugins.
     */
    typescriptCheck({ srcTsConfigPath: clientApp.srcTsConfigPath }),
    validateEnv(clientApp.env.schemaValidationModulePath),
    react(options?.reactOptions),
    ssr({
      clientEntrySrc: clientApp.entryPoints.client,
      ssrEntrySrc: clientApp.entryPoints.ssr,
      ssrPaths: clientApp.prerender.paths,
      spaFallbackFile: clientApp.prerender.spaFallbackFile,
    }),
  ];
}
