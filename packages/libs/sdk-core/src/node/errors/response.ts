import type { ErrorRequestHandler, Response } from "express";
import { HttpError, toHttpErrorBody } from "../../HttpError.js";
import * as httpErrors from "./httpErrors.js";
import { reportUnexpectedServerError } from "./report.js";
import * as unknownErrors from "./unknownErrors.js";

type ErrorResponseOptions = { includeErrorDetails: boolean };

/**
 * Makes the Express error handler that turns anything thrown while handling a
 * request into a JSON error response.
 *
 * 1. An `HttpError` is thrown on purpose, so we respond with it as is.
 * 2. Anything else is unexpected:
 *    - `http-errors` package errors, which are thrown by `express`, are
 *      properly transformed into `HttpError`s.
 *    - For the rest of errors, we try to make a choice based on their fields.
 *      If we manage to find a valid status code, we return a best bet
 *      `HttpError`, otherwise we default to a generic 500 error.
 *
 * Every error that ends with a 5xx status is reported, an `HttpError`
 * included.
 *
 * @param options.includeErrorDetails Whether to attach otherwise hidden data
 * (message, stack trace) to the response of an unexpected error.
 */
export function makeErrorHandler(
  options: ErrorResponseOptions,
): ErrorRequestHandler {
  return (error: unknown, _request, response, next) => {
    const httpError = toHttpError(error, options);
    if (httpError.status >= 500) {
      void reportUnexpectedServerError(error, { source: "request" });
    }
    if (response.headersSent) {
      next(error);
      return;
    }
    sendHttpError(response, httpError);
  };
}

function sendHttpError(response: Response, httpError: HttpError): void {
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

function toHttpError(error: unknown, options: ErrorResponseOptions): HttpError {
  if (error instanceof HttpError) {
    return error;
  }
  // `express` uses `http-errors` package to create errors
  return httpErrors.isHttpErrorsError(error)
    ? httpErrors.toHttpError(error, options)
    : unknownErrors.toHttpError(error, options);
}
