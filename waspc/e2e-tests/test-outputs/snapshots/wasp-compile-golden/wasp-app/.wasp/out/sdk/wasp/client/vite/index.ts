import type { WaspPluginOptions } from "@wasp/lib-client/node/vite";
import * as path from "node:path";
import type { PluginOption } from "vite";
import clientApp from "./clientApp.json" with { type: "json" };
import { makeWaspPlugin } from "./plugins/wasp.js";

// PUBLIC API
export type { WaspPluginOptions };

// PUBLIC API
export function wasp(options?: WaspPluginOptions): PluginOption {
  return makeWaspPlugin(
    clientApp,
    path.join(import.meta.dirname, "virtual-files/files"),
    options,
  );
}
