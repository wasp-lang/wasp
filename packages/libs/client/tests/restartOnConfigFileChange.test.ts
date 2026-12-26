import { readFileSync } from "node:fs";
import * as fs from "node:fs/promises";
import * as os from "node:os";
import * as path from "node:path";
import {
  createLogger,
  createServer,
  type InlineConfig,
  type ViteDevServer,
} from "vite";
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
      server = await createTestServer({
        server: { middlewareMode: true, ws: false },
      });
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

  it(
    "prints the server's URLs after a restart that changes the base",
    {
      timeout: 15_000,
    },
    async () => {
      const infoMessages: string[] = [];
      const customLogger = createLogger("silent");
      customLogger.info = (message) => infoMessages.push(message);

      server = await createTestServer({
        customLogger,
        server: { host: "127.0.0.1", port: 0, ws: false },
        plugins: [
          {
            name: "base-from-config-file",
            config: () => ({
              base: JSON.parse(readFileSync(configFilePath, "utf-8")).baseDir,
            }),
          },
        ],
      });
      await server.listen();

      await vi.waitFor(
        async () => {
          await writeConfigFile({ baseDir: "/new-base/" });
          expect(infoMessages.join("\n")).toContain("/new-base/");
        },
        { timeout: 10_000, interval: 200 },
      );
    },
  );

  function createTestServer(config: InlineConfig): Promise<ViteDevServer> {
    return createServer({
      root: viteRootDir,
      configFile: false,
      logLevel: "silent",
      ...config,
      plugins: [
        restartOnConfigFileChange(configFilePath),
        {
          name: "count-server-starts",
          configureServer() {
            serverStartCount++;
          },
        },
        ...(config.plugins ?? []),
      ],
    });
  }

  function writeConfigFile(config: { baseDir: string }): Promise<void> {
    return fs.writeFile(configFilePath, JSON.stringify(config));
  }
});
