import * as path from "node:path";
import type { Plugin } from "vite";
import type { VirtualUserModuleMap } from "../waspVitePluginConfig.js";
import { NITRO_ENVIRONMENT_NAME } from "./environments.js";

/**
 * Resolves virtual modules pointing to user's modules.
 * Virtual user modules allow Wasp code to depend on user code at runtime,
 * without depending on the user's project during compile time.
 *
 * The client and the server can use different user modules, so each
 * environment gets its own map.
 */
export function virtualUserModules({
  client,
  server,
}: {
  client: VirtualUserModuleMap;
  server: VirtualUserModuleMap;
}): Plugin {
  let projectRootDir!: string;

  return {
    name: "wasp:virtual-user-modules",
    enforce: "pre",
    configResolved(config) {
      projectRootDir = config.root;
    },
    async resolveId(id, importer, options) {
      const virtualUserModuleMap =
        this.environment.name === NITRO_ENVIRONMENT_NAME ? server : client;
      const userModulePath = Object.hasOwn(virtualUserModuleMap, id)
        ? virtualUserModuleMap[id]
        : undefined;
      if (userModulePath !== undefined) {
        const absPath = path.resolve(projectRootDir, userModulePath);
        return this.resolve(absPath, importer, { ...options, skipSelf: true });
      }
      return null;
    },
  };
}
