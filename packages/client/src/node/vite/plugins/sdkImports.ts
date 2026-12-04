import { readSdkExports, resolveSdkImport } from "@wasp/sdk/node/sdk";
import type { Plugin } from "vite";

/**
 * Resolves `wasp/*` imports to the generated SDK. The SDK isn't installed in
 * `node_modules`, so Vite can't find it on its own.
 */
export function sdkImports(sdkDir: string): Plugin {
  const sdkExports = readSdkExports(sdkDir);

  return {
    name: "wasp:sdk-imports",
    enforce: "pre",
    resolveId(source, importer, options) {
      const sdkFilePath = resolveSdkImport(sdkDir, sdkExports, source);
      return sdkFilePath === undefined
        ? null
        : this.resolve(sdkFilePath, importer, { ...options, skipSelf: true });
    },
  };
}
