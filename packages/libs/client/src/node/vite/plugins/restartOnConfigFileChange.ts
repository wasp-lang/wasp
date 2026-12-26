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
      const restartIfConfigFile = async (changedFilePath: string) => {
        if (path.normalize(changedFilePath) !== configFilePath) {
          return;
        }

        const { logger, base: prevBase } = server.config;
        try {
          await server.restart();
        } catch (e) {
          logger.error(String(e));
          return;
        }

        // Vite doesn't print the URLs again on restart, but browser tabs
        // opened at the old base stop working, so we point to the new one.
        const { base, server: serverOptions } = server.config;
        if (base !== prevBase && !serverOptions.middlewareMode) {
          logger.info("");
          server.printUrls();
        }
      };

      // Vite doesn't watch the file on its own because it's outside of its
      // root. The watcher still skips it if it matches `server.watch.ignored`.
      server.watcher.add(configFilePath);
      server.watcher.on("change", restartIfConfigFile);
    },
  };
}
