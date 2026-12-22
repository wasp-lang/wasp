import type { Application } from "express";

/**
 * Runs once when the server starts, before it handles any request.
 *
 * It can return a function that undoes what it set up (e.g. closes a
 * connection or stops a timer). Wasp calls it when the server stops, and in
 * development also before it runs your changed code.
 */
export type ServerSetupFn = (
  context: ServerSetupFnContext,
) => ServerSetupFnResult | Promise<ServerSetupFnResult>;

export type ServerSetupFnResult = void | ServerCleanupFn;

export type ServerCleanupFn = () => void | Promise<void>;

export type ServerSetupFnContext = {
  /** The Express app that handles your APIs. */
  app: Application;
  /**
   * @deprecated `setupFn` doesn't receive the HTTP server anymore. See
   * https://wasp.sh/docs/0.27/migration-guide#setupfn
   */
  server: ServerWasRemovedFromSetupFn;
};

/**
 * Its only purpose is to show the reason in the type errors of code that still
 * uses the HTTP server.
 */
export interface ServerWasRemovedFromSetupFn {
  "`setupFn` doesn't receive the HTTP server anymore. See https://wasp.sh/docs/0.27/migration-guide#setupfn": never;
}
