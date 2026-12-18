import fs from "node:fs/promises";
import * as path from "node:path";
import type { Plugin } from "vite";
import {
  makeVirtualFilesResolver,
  type VirtualFiles,
} from "../virtualFilesResolver.js";

/**
 * Serves the entry points that Wasp generates from the app. The file of each
 * one is in `virtualFilesDir`, named after the basename of its ID.
 */
export function virtualWaspModules(
  virtualFileIds: string[],
  virtualFilesDir: string,
): Plugin {
  const resolveVirtualFiles = makeVirtualFilesResolver(
    virtualFileIds.map((id) => {
      const filePath = path.join(virtualFilesDir, path.basename(id));
      return {
        id,
        path: filePath,
        getContent: () => fs.readFile(filePath, "utf-8"),
      };
    }),
  );
  let virtualFiles!: VirtualFiles;

  return {
    name: "wasp:virtual-wasp-modules",
    enforce: "pre",
    configResolved(config) {
      virtualFiles = resolveVirtualFiles(config.root);
    },
    resolveId: (id) => virtualFiles.ids.get(id),
    async load(id) {
      const file = virtualFiles.files.get(id);
      if (!file) return;
      this.addWatchFile(file.path);
      return await file.getContent();
    },
  };
}
