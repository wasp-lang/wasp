import * as fs from "node:fs/promises";
import * as os from "node:os";
import * as path from "node:path";
import { createServer, type ViteDevServer } from "vite";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { restartOnConfigFileChange } from "../src/node/vite/plugins/restartOnConfigFileChange";

describe("restartOnConfigFileChange", () => {
  let tmpDir: string;
  let viteRootDir: string;
  let configFilePath: string;
  let server: ViteDevServer;
  let serverStartCount: number;

  beforeEach(async () => {
    // `realpath` because the OS's temp dir can be a symlink (e.g. on macOS),
    // and the file watcher reports real paths.
    tmpDir = await fs.realpath(
      await fs.mkdtemp(path.join(os.tmpdir(), "wasp-lib-client-")),
    );
    viteRootDir = path.join(tmpDir, "root");
    await fs.mkdir(viteRootDir);
    // Outside of the Vite root, so Vite doesn't watch it on its own.
    configFilePath = path.join(tmpDir, "waspVitePluginConfig.json");
    await writeConfigFile({ baseDir: "/" });

    serverStartCount = 0;
    server = await createServer({
      root: viteRootDir,
      configFile: false,
      logLevel: "silent",
      server: { middlewareMode: true, ws: false },
      plugins: [
        restartOnConfigFileChange(configFilePath),
        {
          name: "count-server-starts",
          configureServer() {
            serverStartCount++;
          },
        },
      ],
    });
  });

  afterEach(async () => {
    await server.close();
    await fs.rm(tmpDir, { recursive: true, force: true });
  });

  it(
    "restarts the dev server when the config file changes",
    {
      timeout: 15_000,
    },
    async () => {
      expect(serverStartCount).toBe(1);

      // We write the file on each attempt because the watcher might not be
      // ready to report changes yet on the first ones.
      await vi.waitFor(
        async () => {
          await writeConfigFile({ baseDir: "/new-base/" });
          expect(serverStartCount).toBeGreaterThan(1);
        },
        { timeout: 10_000, interval: 200 },
      );
    },
  );

  function writeConfigFile(config: { baseDir: string }): Promise<void> {
    return fs.writeFile(configFilePath, JSON.stringify(config));
  }
});
