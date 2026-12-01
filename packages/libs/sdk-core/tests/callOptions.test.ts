import ky, { isTimeoutError as isKyTimeoutError } from "ky";
import { afterEach, describe, expect, it, vi } from "vitest";
import { toKyOptions } from "../src/browser/operations/callOptions";

describe("toKyOptions", () => {
  it("leaves out the options that weren't given", () => {
    expect(toKyOptions()).toEqual({});
    expect(toKyOptions({ timeout: undefined })).toEqual({});
  });

  it("ignores a second argument that isn't an options object", () => {
    expect(toKyOptions(null as any)).toEqual({});
    expect(toKyOptions(3 as any)).toEqual({});
  });

  it("passes the given options", () => {
    expect(toKyOptions({ timeout: false })).toEqual({ timeout: false });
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
    let error: unknown;
    void api
      .post("http://localhost/", toKyOptions({ timeout: undefined }))
      .json()
      .catch((caughtError: unknown) => (error = caughtError));

    // ky's own default timeout is 10 seconds.
    await vi.advanceTimersByTimeAsync(60_000);
    expect(error).toBeUndefined();
  });

  it("throws ky's `TimeoutError` when the given timeout passes", async () => {
    const error = await api
      .post("http://localhost/", toKyOptions({ timeout: 10 }))
      .json()
      .catch((error: unknown) => error);

    expect(isKyTimeoutError(error)).toBe(true);
  });
});
