import type { NitroConfig } from "nitro/types";
import { nitro } from "nitro/vite";
import { existsSync, readFileSync } from "node:fs";
import * as path from "node:path";
import type { Plugin, PluginOption } from "vite";
import type { WaspVitePluginConfig } from "../waspVitePluginConfig.js";
import { devBasePath } from "./devBasePath.js";
import { nitroDevHtml } from "./nitroDevHtml.js";
import { ssrReload } from "./ssrReload.js";

// Pins the behavior of Nitro's presets, so a new Nitro version doesn't change
// the built app. https://nitro.build/config#compatibilitydate
const NITRO_COMPATIBILITY_DATE = "2026-12-01";

const DEFAULT_NITRO_PRESET = "node-server";

/**
 * Runs Wasp's server with Nitro, in the same dev server and build as the
 * client. Nitro serves the files, the API and the pages of the app.
 */
export function waspNitro(config: WaspVitePluginConfig): PluginOption {
  // Vitest tests the user's code directly, it doesn't need a running server.
  if (process.env["VITEST"]) {
    return [];
  }

  return [
    // Has to come before Nitro, which would answer the requests.
    devBasePath(),
    // Has to come before Nitro, so it can wrap the responses Nitro sends.
    nitroDevHtml(),
    ssrReload(),
    // Has to come before Nitro, which reads the config when its own `config`
    // hook runs.
    nitroConfig(config),
    nitro(),
  ];
}

function nitroConfig(config: WaspVitePluginConfig): Plugin {
  return {
    name: "wasp:nitro-config",
    configEnvironment(name) {
      // Nitro copies the source maps of this build into the client's public
      // files. We only use it to prerender.
      return name === "ssr" ? { build: { sourcemap: false } } : undefined;
    },
    config(userConfig, { command }) {
      const projectDir = path.resolve(userConfig.root ?? ".");
      const inProjectDir = (relPath: string) =>
        path.resolve(projectDir, relPath);

      const { server, prerender } = config;
      const isBuild = command === "build";
      const publicDir = userConfig.publicDir ?? "public";
      const preset = process.env["NITRO_PRESET"] || DEFAULT_NITRO_PRESET;

      return {
        environments: {
          ssr: {
            build: {
              rolldownOptions: { input: config.virtualWaspModuleIds.ssrEntry },
            },
          },
          ...(isBuild && {
            client: {
              build: {
                rolldownOptions: {
                  input: config.virtualWaspModuleIds.clientEntry,
                },
              },
            },
          }),
        },
        nitro: {
          preset,
          compatibilityDate: NITRO_COMPATIBILITY_DATE,
          // Express needs Node.js requests, and this preset doesn't use them by
          // default.
          vercel: { entryFormat: "node" },

          // Nitro loads `.env` files from its root directory into the process
          // that also builds the client. We don't want it to find the user's.
          rootDir: inProjectDir(server.rootDir),
          buildDir: inProjectDir(path.join(server.rootDir, ".nitro")),
          ...(isBuild &&
            // Other presets have their own output structure.
            preset === DEFAULT_NITRO_PRESET && {
              output: {
                dir: inProjectDir(server.buildDir),
                publicDir: inProjectDir(config.clientBuildDir),
              },
            }),

          // Wasp registers everything explicitly. Without this, Nitro would
          // pick up handlers from the directories of the generated server.
          serverDir: false,
          serverEntry: false,

          plugins: [inProjectDir(server.startupPluginPath)],
          handlers: [
            {
              route: "/**",
              middleware: true,
              handler: inProjectDir(server.expressHandlerPath),
            },
            ...(server.webSocket
              ? [
                  {
                    route: `${server.webSocket.route}/**`,
                    ws: true,
                    lazy: true,
                    handler: inProjectDir(server.webSocket.upgradeHandlerPath),
                  },
                  {
                    route: `${server.webSocket.route}/**`,
                    lazy: true,
                    handler: inProjectDir(server.webSocket.pollingHandlerPath),
                  },
                ]
              : []),
            // Express handles the routes that exist, so the rest don't get the
            // app's page. Socket.IO answers the requests on its own route.
            ...server.waspRoutes
              .filter((route) => route !== server.webSocket?.route)
              .map((route) => ({
                route: `${route}/**`,
                handler: inProjectDir(server.notFoundHandlerPath),
              })),
          ],
          features: { websocket: server.webSocket !== undefined },

          renderer: {
            handler: inProjectDir(
              isBuild
                ? server.builtPageRendererPath
                : server.ssrPageRendererPath,
            ),
          },
          virtual: {
            // The server returns this page for all paths that aren't
            // prerendered, so we include it in the server's code.
            "#wasp/spa-fallback-page": () => {
              const filePath = inProjectDir(
                path.join(config.clientBuildDir, prerender.spaFallbackFile),
              );
              const html = existsSync(filePath)
                ? readFileSync(filePath, "utf-8")
                : "";
              return `export default ${JSON.stringify(html)};`;
            },
          },
          prerender: {
            routes: [...prerender.paths, `/${prerender.spaFallbackFile}`],
            crawlLinks: false,
            failOnError: true,
          },
          hooks: {
            // Prerendering only needs the pages. The rest of the server needs
            // env variables that aren't available when building.
            "prerender:config": (prerendererConfig: NitroConfig) => {
              prerendererConfig.plugins = [];
              prerendererConfig.handlers = [];
              prerendererConfig.renderer = {
                handler: inProjectDir(server.ssrPageRendererPath),
              };
            },
          },

          publicAssets: publicDir ? [{ dir: inProjectDir(publicDir) }] : [],
          // Built files need a directory that can't clash with the app's pages.
          buildAssetsDir: "_wasp",

          // The user's code and the SDK aren't regular dependencies: they need
          // Vite to transform them, and to reload them in development.
          noExternals: [
            inProjectDir(server.sdkDir),
            inProjectDir(config.srcDir),
          ],
          traceDeps: server.traceDeps,
          sourcemap: true,
        },
      };
    },
  };
}
