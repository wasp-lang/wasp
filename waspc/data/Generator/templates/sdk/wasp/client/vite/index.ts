import {
  makeWaspPlugin,
  type WaspPluginOptions,
} from "@wasp/lib-client/node/vite";
import * as path from "node:path";
import type { PluginOption } from "vite";
import generatedConfig from "./config.json" with { type: "json" };

export type { WaspPluginOptions };

export function wasp(options?: WaspPluginOptions): PluginOption {
  return makeWaspPlugin(
    {
      config: generatedConfig,
      virtualFilesDir: path.join(import.meta.dirname, "virtual-files/files"),
    },
    options,
  );
}
