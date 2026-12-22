import type { EnvironmentModuleNode, Plugin } from "vite";

/**
 * After a change, Nitro only runs again the changed file and the files that
 * import it. The page renderer needs to run everything again: it calls the
 * user's client setup function, which configures state that lives in the SDK,
 * and it can only do that once for each instance of the SDK.
 */
export function ssrReload(): Plugin {
  return {
    name: "wasp:ssr-reload",
    apply: "serve",
    hotUpdate({ modules, timestamp }) {
      if (this.environment.name !== "ssr" || modules.length === 0) {
        return;
      }

      const invalidated = new Set<EnvironmentModuleNode>();
      for (const module of modules) {
        this.environment.moduleGraph.invalidateModule(
          module,
          invalidated,
          timestamp,
        );
      }
      // Nitro reloads everything if we don't tell it which file changed.
      this.environment.hot.send({ type: "full-reload" });

      // Stops Nitro and Vite from also doing a partial reload.
      return [];
    },
  };
}
