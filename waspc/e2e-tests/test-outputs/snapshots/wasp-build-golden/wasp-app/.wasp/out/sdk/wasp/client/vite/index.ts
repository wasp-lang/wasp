import {
  makeWaspPlugin,
  type WaspPluginOptions,
} from "@wasp/lib-client/node/vite";
import * as path from "node:path";
import type { PluginOption } from "vite";
import config from "./waspVitePluginConfig.json" with { type: "json" };

// PUBLIC API
export type { WaspPluginOptions };

// PUBLIC API
export function wasp(options?: WaspPluginOptions): PluginOption {
  return makeWaspPlugin(
    config,
    path.join(import.meta.dirname, "virtual-files"),
    options,
  );
}
