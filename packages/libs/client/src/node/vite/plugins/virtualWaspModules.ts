import fs from "node:fs/promises";
import * as path from "node:path";
import type { Plugin } from "vite";
import {
  makeVirtualFilesResolver,
  type VirtualFiles,
} from "../virtualFilesResolver.js";

/**
 * Resolves virtual modules pointing to the files Wasp generates for the app.
 * Virtual Wasp modules let the user's project be the Vite project, without
 * it holding aforementioned generated files.
 */
export function virtualWaspModules(
  virtualModuleIds: string[],
  virtualFilesAbsDir: string,
): Plugin {
  const resolveVirtualFiles = makeVirtualFilesResolver(
    virtualModuleIds.map((id) => {
      const filePath = path.join(virtualFilesAbsDir, path.basename(id));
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
    resolveId(id) {
      // Nitro adds queries to the IDs of modules (e.g. `?assets=client` for the
      // URLs of the built files of a module).
      const { baseId, query } = splitQuery(id);
      const resolvedId = virtualFiles.ids.get(baseId);
      return resolvedId && resolvedId + query;
    },
    async load(id) {
      const file = virtualFiles.files.get(id);
      if (!file) return;
      this.addWatchFile(file.path);
      return await file.getContent();
    },
  };
}

function splitQuery(id: string): { baseId: string; query: string } {
  const queryStart = id.indexOf("?");
  return queryStart === -1
    ? { baseId: id, query: "" }
    : { baseId: id.slice(0, queryStart), query: id.slice(queryStart) };
}
