import { readFileSync } from "node:fs";
import type { WaspVitePluginConfig } from "./waspVitePluginConfig.js";

/**
 * Vite loads the user's Vite config again when it restarts, but Node.js caches
 * the modules it imports. So we have to read the file ourselves.
 */
export function readWaspVitePluginConfig(
  configFilePath: string,
): WaspVitePluginConfig {
  return JSON.parse(readFileSync(configFilePath, "utf-8"));
}
