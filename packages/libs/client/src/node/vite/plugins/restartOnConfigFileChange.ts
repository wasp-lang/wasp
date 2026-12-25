import * as path from "node:path";
import type { Plugin } from "vite";

/**
 * Restarts the dev server when Wasp regenerates the Wasp plugin's config file
 * with different content (e.g. after `client.baseDir` changes).
 *
 * The Wasp plugin reads that file only when Vite loads its config, and uses it
 * for options that Vite can't change while running (e.g. `base`). Restarting
 * makes Vite load its config again, which recreates the Wasp plugin.
 */
export function restartOnConfigFileChange(configFileAbsPath: string): Plugin {
  const configFilePath = path.normalize(configFileAbsPath);

  return {
    name: "wasp:restart-on-config-file-change",
    apply: "serve",
    configureServer(server) {
      const restartIfConfigFile = (changedFilePath: string) => {
        if (path.normalize(changedFilePath) === configFilePath) {
          void server.restart();
        }
      };

      // Vite doesn't watch the file on its own when it's outside of its root,
      // or in a directory that it ignores.
      server.watcher.add(configFilePath);
      server.watcher.on("change", restartIfConfigFile);
    },
  };
}
