import type { RequestHandler, Response } from "express";
import type { ServerResponse } from "node:http";

export const defineHandler = <T extends RequestHandler>(middleware: T): T =>
  middleware;

export function redirect(res: Response, redirectUri: string) {
  return res.status(302).setHeader("Location", redirectUri).end();
}

/**
 * Returns an `AbortSignal` that aborts when the client disconnects before the
 * response has been fully sent.
 */
export function createClientDisconnectSignal(res: ServerResponse): AbortSignal {
  const controller = new AbortController();

  const abortIfClientDisconnected = () => {
    if (hasClientDisconnected(res)) {
      controller.abort(
        new DOMException(
          "The client disconnected before the response was sent.",
          "AbortError",
        ),
      );
    }
  };

  // "close" is not re-emitted for listeners added after the fact.
  if (res.closed) {
    abortIfClientDisconnected();
  } else {
    res.once("close", abortIfClientDisconnected);
  }

  return controller.signal;
}

/**
 * Whether the client disconnected before the response was fully sent.
 */
export function hasClientDisconnected(res: ServerResponse): boolean {
  // The response closes both when it finishes normally and when the
  // connection drops early. We tell them apart with `writableFinished`.
  // (The request's "close" is no use here, since it fires as soon as the body
  // has been read.)
  return res.closed && !res.writableFinished;
}
