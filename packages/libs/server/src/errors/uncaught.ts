import {
  reportFatalServerError,
  reportUnexpectedServerError,
} from "./report.js";

/**
 * In development, the server's code runs again in the same process whenever it
 * changes. We keep the listeners here so the new ones can replace them.
 */
const globalState = globalThis as typeof globalThis & {
  __waspUncaughtErrorListeners?: UncaughtErrorListeners;
};

type UncaughtErrorListeners = {
  uncaughtException: (error: unknown) => Promise<void>;
  unhandledRejection: (reason: unknown) => void;
};

/**
 * Reports the errors that reach the Node.js process, e.g. an error thrown in
 * a timer or a rejected promise that nobody awaited.
 *
 * @see https://nodejs.org/api/process.html#event-uncaughtexception
 * @see https://nodejs.org/api/process.html#event-unhandledrejection
 */
export function listenForUncaughtServerErrors({
  exitOnUncaughtException,
}: {
  exitOnUncaughtException: boolean;
}): void {
  const previousListeners = globalState.__waspUncaughtErrorListeners;
  if (previousListeners) {
    process.off("uncaughtException", previousListeners.uncaughtException);
    process.off("unhandledRejection", previousListeners.unhandledRejection);
  }

  const listeners: UncaughtErrorListeners = {
    // Node.js prints an uncaught exception and exits. We report it first, and
    // still exit because the server can be in a broken state after it.
    uncaughtException: async (error) => {
      await reportFatalServerError(error, {
        source: "process",
        event: "uncaughtException",
      });
      if (exitOnUncaughtException) {
        process.exit(1);
      }
    },
    // An unhandled rejection is usually a promise nobody awaited, which doesn't
    // break the server, so we report it and keep running.
    unhandledRejection: (reason) => {
      void reportUnexpectedServerError(reason, {
        source: "process",
        event: "unhandledRejection",
      });
    },
  };
  process.on("uncaughtException", listeners.uncaughtException);
  process.on("unhandledRejection", listeners.unhandledRejection);
  globalState.__waspUncaughtErrorListeners = listeners;
}
