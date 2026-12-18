import { isBuiltin } from "node:module";
import { defineConfig } from "tsdown";

export default defineConfig({
  entry: {
    index: "./src/index.ts",
    node: "./src/node/index.ts",
  },
  platform: "neutral",
  deps: {
    // The "neutral" platform doesn't know about Node.js built-ins, and warns
    // about them being unresolved. The Node.js entry does use them.
    neverBundle: (id) => isBuiltin(id),
  },
  unbundle: true,
  outDir: "dist",
  dts: { sourcemap: true },
  sourcemap: true,
  fixedExtension: true,
  attw: { profile: "esm-only", level: "error" },
});
