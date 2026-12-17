{{={= =}=}}
import resolve from "@rollup/plugin-node-resolve";
import { importAliases } from "@wasp/sdk-core/node/sdk";
import path from "node:path";
import esbuild from "rollup-plugin-esbuild";
import { virtualUserModules } from "./plugins/virtualUserModules.js";

const serverDir = path.resolve(import.meta.dirname, "..");
const srcTsConfigFile = path.resolve(serverDir, "{= srcTsConfigPath =}");

/**
 * @param {string} inputFilePath
 * @param {string} outputFilePath
 * @returns {import("rollup").RollupOptions}
 */
export function createRollupBundle(inputFilePath, outputFilePath) {
  return {
    input: inputFilePath,
    output: {
      file: outputFilePath,
      format: "es",
      sourcemap: true,
    },
    plugins: [
      // The SDK's files end up in the bundle, because its relative imports
      // have no file extensions, so only a bundler can resolve them (see
      // https://github.com/wasp-lang/wasp/issues/2492).
      importAliases(srcTsConfigFile),
      virtualUserModules(),
      // We added `".ts"` to the default `extensions` array value
      // (default is `[".mjs", ".js", ".json", ".node"]`).
      // This is because the `virtualUserModules` plugin
      // can resolve user virtual modules to TypeScript files.
      resolve({ extensions: [".mjs", ".js", ".ts", ".json", ".node"] }),
      esbuild({
        target: "esnext",
      }),
    ],
    // We don't want to bundle any of the node_module deps because we want to
    // keep them as external dependencies. Rollup asks about an import before
    // and after it resolves it, and only the resolved path says where it is.
    external: (source, _importer, isResolved) =>
      isResolved && /node_modules/.test(source),
  }
}
