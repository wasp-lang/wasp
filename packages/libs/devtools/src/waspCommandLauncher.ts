import type { DevToolsChildProcessTerminalSession } from "@vitejs/devtools-kit";
import {
  createProcessLauncher,
  type ProcessLauncherOptions,
} from "@vitejs/devtools-kit/node";
import { createServer } from "node:net";
import { setTimeout as sleep } from "node:timers/promises";
import type { Plugin } from "vite";

// `wasp dev` passes the path to its own executable, so the panel uses the
// same Wasp binary as the app.
const WASP_COMMAND_BIN = process.env["WASP_EXE_PATH"] ?? "wasp";

interface WaspCommandLauncherOptions
  extends Pick<
    ProcessLauncherOptions,
    "id" | "title" | "icon" | "description"
  > {
  /** The Wasp command to run. It must accept a `--port <port>` option. */
  command: string[];
  env?: Record<string, string>;
}

/**
 * Creates a DevTools panel that runs a Wasp command which starts a server, and
 * embeds that server once it's up.
 */
export function createWaspCommandLauncher({
  command,
  env,
  title,
  ...options
}: WaspCommandLauncherOptions): Plugin {
  let serverUrl = "";
  let serverSession: DevToolsChildProcessTerminalSession | undefined;

  return {
    ...createProcessLauncher({
      ...options,
      title,
      buttonStart: `Start ${title}`,
      buttonLoading: `Starting ${title}…`,
      process: async () => {
        const port = await findFreePort();
        serverUrl = `http://localhost:${port}/`;
        return {
          command: WASP_COMMAND_BIN,
          args: [...command, "--port", String(port)],
          env,
        };
      },
      serve: {
        onReady: async (session) => {
          serverSession = session;
          await waitForServer(serverUrl, () => session.status === "running");
          return serverUrl;
        },
      },
    }),
    apply: "serve",
    configureServer(server) {
      server.httpServer?.once("close", () => {
        void serverSession?.terminate();
      });
    },
  };
}

/**
 * Finds a port that's free right now, for the panels that start a server.
 *
 * We use the mechanism where a `0` port tells the operating system to assign an
 * available port automatically.
 *
 * There's a small chance for a race condition where the port becomes occupied
 * immediately after being found free and before starting the panel's server,
 * but this is generally rare and acceptable for a local dev tool.
 */
function findFreePort(): Promise<number> {
  return new Promise((resolvePort, reject) => {
    const server = createServer();
    server.unref();
    server.on("error", reject);
    server.listen(0, () => {
      const address = server.address();
      server.close(() => {
        if (address && typeof address === "object") {
          resolvePort(address.port);
        } else {
          reject(new Error("Couldn't find a free port."));
        }
      });
    });
  });
}

// Generous, since the server's first start can include installing its
// dependencies.
const WAIT_FOR_SERVER_TIMEOUT_MS = 60_000;

/**
 * Waits until `url` responds. Throws if the server's process exits first, or if
 * the server takes too long, so the launcher shows an error.
 */
async function waitForServer(
  url: string,
  isProcessRunning: () => boolean,
): Promise<void> {
  const deadline = Date.now() + WAIT_FOR_SERVER_TIMEOUT_MS;
  while (Date.now() < deadline) {
    if (!isProcessRunning()) {
      throw new Error(`The server for ${url} exited before it was ready.`);
    }
    try {
      const response = await fetch(url);
      if (response.ok) {
        return;
      }
    } catch {
      // Not listening yet.
    }
    await sleep(250);
  }
  throw new Error(`The server for ${url} didn't start in time.`);
}
