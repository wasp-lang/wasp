import {
  makeWaspPlugin,
  type WaspPluginOptions,
} from "@wasp/lib-client/node/vite";
import * as path from "node:path";
import type { PluginOption } from "vite";
import generatedPluginConfig from "./config.json" with { type: "json" };

// PUBLIC API
export type { WaspPluginOptions };

// PUBLIC API
export function wasp(options?: WaspPluginOptions): PluginOption {
  return makeWaspPlugin(
    {
      config: generatedPluginConfig,
      virtualFilesDir: path.join(import.meta.dirname, "virtual-files/files"),
    },
    options,
  );
}
