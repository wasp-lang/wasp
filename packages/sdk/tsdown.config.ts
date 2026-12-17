import { defineConfig } from "tsdown";

export default defineConfig({
  entry: {
    // What Wasp's build tooling needs to find the generated SDK.
    sdk: "./src/node/sdk/index.ts",
  },
  platform: "node",
  unbundle: true,
  outDir: "dist",
  dts: { sourcemap: true },
  sourcemap: true,
  fixedExtension: true,
  attw: { profile: "esm-only", level: "error" },
});
