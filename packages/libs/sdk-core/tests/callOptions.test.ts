import ky, { isTimeoutError as isKyTimeoutError } from "ky";
import { afterEach, describe, expect, it, vi } from "vitest";
import { isAbortError } from "../src/browser/errors";
import { toKyOptions } from "../src/browser/operations/callOptions";

describe("toKyOptions", () => {
  it("leaves out the options that weren't given", () => {
    expect(toKyOptions()).toEqual({});
    expect(toKyOptions({ timeout: undefined, signal: undefined })).toEqual({});
  });

  it("passes the given options", () => {
    const signal = new AbortController().signal;
    expect(toKyOptions({ timeout: false, signal })).toEqual({
      timeout: false,
      signal,
    });
    expect(toKyOptions({ timeout: 0 })).toEqual({ timeout: 0 });
  });
});

// These tests pin down the ky behavior the operation call options rely on.
describe("operation call options in a ky instance without a timeout", () => {
  // A ky instance with the timeout disabled, and a server that never answers.
  const api = ky.extend({
    timeout: false,
    fetch: (input) =>
      new Promise<Response>((_resolve, reject) => {
        // Like `fetch`, it rejects with the reason of the request's signal.
        const { signal } = input as Request;
        if (signal.aborted) {
          reject(signal.reason);
        }
        signal.addEventListener("abort", () => reject(signal.reason));
      }),
  });

  afterEach(() => {
    vi.useRealTimers();
  });

  it("keeps the instance's disabled timeout when no timeout is given", async () => {
    vi.useFakeTimers();
    const controller = new AbortController();
    let error: unknown;
    const request = api
      .post(
        "http://localhost/",
        toKyOptions({ timeout: undefined, signal: controller.signal }),
      )
      .json()
      .catch((caughtError: unknown) => (error = caughtError));

    // ky's own default timeout is 10 seconds.
    await vi.advanceTimersByTimeAsync(60_000);
    expect(error).toBeUndefined();

    controller.abort();
    await request;
    expect(isAbortError(error)).toBe(true);
  });

  it("throws ky's `TimeoutError` when the given timeout passes", async () => {
    const error = await api
      .post("http://localhost/", toKyOptions({ timeout: 10 }))
      .json()
      .catch((error: unknown) => error);

    expect(isKyTimeoutError(error)).toBe(true);
    expect(isAbortError(error)).toBe(false);
  });

  it("throws an abort error when the given signal is aborted", async () => {
    const controller = new AbortController();
    const request = api
      .post("http://localhost/", toKyOptions({ signal: controller.signal }))
      .json()
      .catch((error: unknown) => error);

    controller.abort();
    const error = await request;

    expect(isAbortError(error)).toBe(true);
    expect(isKyTimeoutError(error)).toBe(false);
  });
});
