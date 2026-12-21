import assert from "node:assert/strict";
import * as fs from "node:fs/promises";
import * as os from "node:os";
import * as path from "node:path";
import { test } from "node:test";
import ssr from "../dist/index.mjs";

test("loads the built SSR entry using a file URL (works on Windows and with '#' in paths)", async () => {
  const tempDir = await fs.mkdtemp(path.join(os.tmpdir(), "vite-ssr-#test-"));

  try {
    const ssrEntryFileName = "ssr-entry.mjs";
    const ssrEntryPath = path.join(tempDir, ssrEntryFileName);
    await fs.writeFile(
      ssrEntryPath,
      "export default async (route) => `<html><body>${route}</body></html>`;\n",
      "utf8",
    );

    const plugins = ssr({
      clientEntrySrc: "/client-entry.tsx",
      ssrEntrySrc: ssrEntryPath,
      ssrPaths: ["/"],
      spaFallbackFile: "200.html",
    });

    assert.ok(Array.isArray(plugins));
    const buildPlugin = plugins.find(
      (plugin) =>
        plugin !== null &&
        typeof plugin === "object" &&
        "name" in plugin &&
        plugin.name === "@wasp/lib-vite-ssr:build",
    );
    assert.ok(buildPlugin && typeof buildPlugin === "object");
    assert.ok(
      "config" in buildPlugin && typeof buildPlugin.config === "function",
    );
    assert.ok(
      "load" in buildPlugin &&
        buildPlugin.load &&
        typeof buildPlugin.load === "object",
    );

    const pluginConfig = buildPlugin.config.call({} as never, {} as never, {
      command: "build",
      mode: "production",
    });
    const buildApp = pluginConfig?.builder?.buildApp;
    assert.equal(typeof buildApp, "function");

    const ssrEnv = { config: { build: { outDir: tempDir } } };
    const clientEnv = {};
    let loadedHtml: unknown;

    await buildApp.call(
      {} as never,
      {
        environments: { ssr: ssrEnv, client: clientEnv },
        async build(env: unknown) {
          if (env === ssrEnv) {
            return {
              output: [
                {
                  type: "chunk",
                  isEntry: true,
                  exports: ["default"],
                  fileName: ssrEntryFileName,
                },
              ],
            };
          }
          loadedHtml = await buildPlugin.load.handler.call(
            {} as never,
            "index.html",
            { ssr: false },
          );
          return { output: [] };
        },
      } as never,
    );

    assert.equal(loadedHtml, "<html><body>/</body></html>");
  } finally {
    await fs.rm(tempDir, { recursive: true, force: true });
  }
});
