import fs from "node:fs/promises";
import type { Plugin } from "vite";
import {
  getGeneratedVirtualFilePath,
  type GeneratedViteConfig,
} from "../generatedViteConfig.js";
import {
  makeVirtualFilesResolver,
  type VirtualFiles,
} from "../virtualFilesResolver.js";

/** Serves the entry points that Wasp generates from the app. */
export function virtualWaspModules(
  generatedConfig: GeneratedViteConfig,
  generatedViteDir: string,
): Plugin {
  const resolveVirtualFiles = makeVirtualFilesResolver(
    [
      generatedConfig.clientEntryPointPath,
      generatedConfig.routesEntryPointPath,
      generatedConfig.ssrEntryPointPath,
    ].map((id) => {
      const path = getGeneratedVirtualFilePath(generatedViteDir, id);
      return { id, path, getContent: () => fs.readFile(path, "utf-8") };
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
