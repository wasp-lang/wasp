import { defineConfig } from "tsdown";

export default defineConfig({
  entry: {
    vite: "./src/node/vite/index.ts",
  },
  platform: "node",
  unbundle: true,
  outDir: "dist",
  dts: { sourcemap: true },
  sourcemap: true,
  fixedExtension: true,
  attw: { profile: "esm-only", level: "error" },
});
