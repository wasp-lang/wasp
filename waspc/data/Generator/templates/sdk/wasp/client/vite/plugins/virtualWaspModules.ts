{{={= =}=}}
import type { Plugin } from "vite";
import {
  getClientEntryTsxContent,
  getRoutesTsxContent,
  getSsrEntryTsxContent,
  getVirtualFilePath,
} from "../virtual-files/index.js";
import { makeVirtualFilesResolver, type VirtualFiles } from "@wasp/lib-sdk-core/node/vite";

const resolveVirtualFiles = makeVirtualFilesResolver([
  { id: "{= clientEntryPointPath =}", load: getClientEntryTsxContent },
  { id: "{= routesEntryPointPath =}", load: getRoutesTsxContent },
  { id: "{= ssrEntryPointPath =}", load: getSsrEntryTsxContent },
]);

export function virtualWaspModules(): Plugin {
  let virtualFiles!: VirtualFiles;

  return {
    name: "wasp:virtual-wasp-modules",
    enforce: "pre",
    configResolved(config) {
      virtualFiles = resolveVirtualFiles(config.root);
    },
    resolveId: (id) => virtualFiles.ids.get(id),
    load(id) {
      const loader = virtualFiles.loaders.get(id);
      return loader?.();
    },
    transform(_code, id) {
      if (virtualFiles.loaders.has(id)) {
        // Vite caches virtual modules and doesn't know which file they come
        // from, so we tell it to reload them when Wasp regenerates the file.
        // We do it here and not in `load`, because Vite ignores watch files
        // added in `load` when a module is first requested by its URL.
        this.addWatchFile(getVirtualFilePath(id));
      }
    },
  };
}
