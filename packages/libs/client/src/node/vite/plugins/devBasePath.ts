import type { Plugin } from "vite";

/**
 * In development, Nitro treats requests outside of the app's base path as if
 * they were inside of it. The built app redirects them, so we do the same.
 */
export function devBasePath(): Plugin {
  return {
    name: "wasp:dev-base-path",
    apply: "serve",
    configureServer(server) {
      const basePath = server.config.base.replace(/\/$/, "");
      if (basePath === "") {
        return;
      }

      server.middlewares.use((req, res, next) => {
        const url = req.url ?? "/";
        const path = url.replace(/\?.*$/s, "");
        if (path === basePath || path.startsWith(`${basePath}/`)) {
          next();
        } else {
          res.writeHead(302, { Location: basePath + url }).end();
        }
      });
    },
  };
}
