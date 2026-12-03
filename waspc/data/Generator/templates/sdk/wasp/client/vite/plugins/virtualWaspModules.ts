{{={= =}=}}
import type { Plugin } from "vite";
import {
  getClientEntryTsxFile,
  getRoutesTsxFile,
  getSsrEntryTsxFile,
} from "../virtual-files/index.js";
import { makeVirtualFilesResolver, type VirtualFiles } from "@wasp/lib-sdk-core/node/vite";

const resolveVirtualFiles = makeVirtualFilesResolver([
  { id: "{= clientEntryPointPath =}", ...getClientEntryTsxFile() },
  { id: "{= routesEntryPointPath =}", ...getRoutesTsxFile() },
  { id: "{= ssrEntryPointPath =}", ...getSsrEntryTsxFile() },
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
    async load(id) {
      const file = virtualFiles.files.get(id);
      if (!file) return;
      this.addWatchFile(file.path);
      return await file.getContent();
    },
  };
}
