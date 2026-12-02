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
      if (!loader) return;
      // Vite doesn't know which file a virtual module comes from, so without
      // this it keeps serving the old content after Wasp regenerates the file.
      this.addWatchFile(getVirtualFilePath(id));
      return loader();
    },
  };
}
