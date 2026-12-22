import type { DevToolsChildProcessTerminalSession } from "@vitejs/devtools-kit";
import {
  createProcessLauncher,
  type ProcessLauncherOptions,
} from "@vitejs/devtools-kit/node";
import { getPort } from "devframe/utils/get-port";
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
  /** How long to wait for the server to respond before showing an error. */
  startTimeoutMs: number;
  /** How long each request that checks if the server is up can take. */
  requestTimeoutMs?: number;
  /** How long to wait between those requests. */
  pollIntervalMs?: number;
}

/**
 * Creates a DevTools panel that runs a Wasp command which starts a server, and
 * embeds that server once it's up.
 */
export function createWaspCommandLauncher({
  command,
  env,
  title,
  startTimeoutMs,
  requestTimeoutMs = 5_000,
  pollIntervalMs = 250,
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
        const port = await getPort({ random: true });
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
          try {
            await waitForServer({
              url: serverUrl,
              isProcessRunning: () => session.status === "running",
              startTimeoutMs,
              requestTimeoutMs,
              pollIntervalMs,
            });
          } catch (error) {
            // The launcher ignores new launches while the process is running, so
            // we stop it to let the user retry. We don't wait for it to exit,
            // because the launcher would then report the exit instead of `error`.
            void session.terminate();
            throw error;
          }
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
 * Waits until `url` responds. Throws if the server's process exits first, or if
 * the server takes too long, so the launcher shows an error.
 */
async function waitForServer({
  url,
  isProcessRunning,
  startTimeoutMs,
  requestTimeoutMs,
  pollIntervalMs,
}: {
  url: string;
  isProcessRunning: () => boolean;
  startTimeoutMs: number;
  requestTimeoutMs: number;
  pollIntervalMs: number;
}): Promise<void> {
  const deadline = Date.now() + startTimeoutMs;
  while (Date.now() < deadline) {
    if (!isProcessRunning()) {
      throw new Error(`The server for ${url} exited before it was ready.`);
    }
    try {
      const response = await fetch(url, {
        signal: AbortSignal.timeout(requestTimeoutMs),
      });
      if (response.ok) {
        return;
      }
    } catch {
      // Not listening or not responding yet.
    }
    await sleep(pollIntervalMs);
  }
  throw new Error(`The server for ${url} didn't start in time.`);
}
