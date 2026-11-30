import type { Response } from "express";
import { HttpError, toHttpErrorBody } from "../../HttpError.js";
import { hasClientDisconnected } from "../http/handlers.js";
import * as httpErrors from "./httpErrors.js";
import { reportUnexpectedServerError } from "./report.js";
import * as unknownErrors from "./unknownErrors.js";

/**
 * Sends anything thrown while handling a request as a JSON error response.
 *
 * 1. An `HttpError` is thrown on purpose, so we send it as is.
 * 2. Anything else is unexpected:
 *    - `http-errors` package errors, which are thrown by `express`, are
 *      properly transformed into `HttpError`s.
 *    - For the rest of errors, we try to make a choice based on their fields.
 *      If we manage to find a valid status code, we return a best bet
 *      `HttpError`, otherwise we default to a generic 500 error.
 *
 * Every unexpected error logs if it's an 5xx error.
 *
 * An abort error thrown after the client disconnected is the handler stopping
 * its work on purpose (e.g., because it passed `context.signal` to `fetch`),
 * so we don't report it. There's also nobody left to send a response to.
 *
 * @param options.includeErrorDetails Whether to attach otherwise hidden data
 * (message, stack trace) to the response of an unexpected error.
 */
export function sendErrorResponse(
  response: Response,
  error: unknown,
  options: ErrorResponseOptions,
): void {
  if (hasClientDisconnected(response) && isAbortError(error)) {
    return;
  }

  const httpError =
    error instanceof HttpError ? error : toHttpError(error, options);

  const { headers } = httpError.response;
  for (const [name, value] of headers) {
    // `Headers` joins repeated headers into one value, except `Set-Cookie`,
    // whose values only `getSetCookie` returns separately.
    if (name !== "set-cookie") {
      response.set(name, value);
    }
  }
  const cookies = headers.getSetCookie();
  if (cookies.length > 0) {
    response.set("Set-Cookie", cookies);
  }
  response.status(httpError.status).json(toHttpErrorBody(httpError));
}

export type ErrorResponseOptions = { includeErrorDetails: boolean };

function toHttpError(
  unexpectedError: unknown,
  options: ErrorResponseOptions,
): HttpError {
  // `express` uses `http-errors` package to create errors
  const httpError = httpErrors.isHttpErrorsError(unexpectedError)
    ? httpErrors.toHttpError(unexpectedError, options)
    : unknownErrors.toHttpError(unexpectedError, options);

  if (httpError.status >= 500) {
    void reportUnexpectedServerError(unexpectedError, { source: "request" });
  }
  return httpError;
}

// Checking the name instead of using `instanceof` also catches abort errors
// that aren't `DOMException`s, e.g. ones some libraries create themselves.
function isAbortError(error: unknown): boolean {
  return (
    typeof error === "object" &&
    error !== null &&
    (error as { name?: unknown }).name === "AbortError"
  );
}
