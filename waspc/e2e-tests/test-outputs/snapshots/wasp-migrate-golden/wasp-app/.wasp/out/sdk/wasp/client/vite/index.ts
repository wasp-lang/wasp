import {
  makeWaspPlugin,
  type WaspPluginOptions,
} from "@wasp/lib-client/node/vite";
import * as path from "node:path";
import type { PluginOption } from "vite";

// PUBLIC API
export type { WaspPluginOptions };

// PUBLIC API
export { waspDevTools } from "./devtools.js";

// PUBLIC API
export function wasp(options?: WaspPluginOptions): PluginOption {
  return makeWaspPlugin(
    path.join(import.meta.dirname, "waspVitePluginConfig.json"),
    path.join(import.meta.dirname, "virtual-files"),
    options,
  );
}
