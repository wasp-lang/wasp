import { expect, test } from "@playwright/test";
import { WASP_SERVER_URL } from "../playwright.config";
import { isRunningInDevMode } from "./helpers";

test.describe("server errors", () => {
  test("a plain error becomes a generic 500", async ({ request }) => {
    const response = await request.get(`${WASP_SERVER_URL}/errors/plain`);

    expect(response.status()).toBe(500);
    expect(await response.json()).toEqual({
      message: "Internal Server Error",
      ...expectedDevelopmentDetails(
        "Internal detail that must not reach the client",
      ),
    });
  });

  test("a plain error reaches the `server.onError` function", async ({
    request,
  }) => {
    await request.get(`${WASP_SERVER_URL}/errors/plain`);

    const response = await request.get(`${WASP_SERVER_URL}/errors/reported`);
    expect(await response.json()).toContainEqual({
      source: "request",
      message: "Internal detail that must not reach the client",
    });
  });

  test("a plain error in a route added in `setupFn` becomes a generic 500 and reaches `server.onError`", async ({
    request,
  }) => {
    const message = "Thrown in a route added in setupFn";

    const response = await request.get(
      `${WASP_SERVER_URL}/errors/setup-fn/plain`,
    );

    expect(response.status()).toBe(500);
    expect(await response.json()).toEqual({
      message: "Internal Server Error",
      ...expectedDevelopmentDetails(message),
    });
    const reported = await request.get(`${WASP_SERVER_URL}/errors/reported`);
    expect(await reported.json()).toContainEqual({
      source: "request",
      message,
    });
  });

  test("an HttpError keeps its status, headers, message, and data", async ({
    request,
  }) => {
    const response = await request.get(
      `${WASP_SERVER_URL}/errors/expected-http`,
    );

    expect(response.status()).toBe(418);
    expect(response.headers()["content-type"]).toContain(
      "application/vnd.teapot+json",
    );
    expect(await response.json()).toEqual({
      message: "I'm a teapot",
      data: { reason: "short and stout" },
    });
  });

  test("an HttpError with a status below 500 doesn't reach `server.onError`", async ({
    request,
  }) => {
    await request.get(`${WASP_SERVER_URL}/errors/expected-http`);

    const response = await request.get(`${WASP_SERVER_URL}/errors/reported`);
    expect(await response.json()).not.toContainEqual({
      source: "request",
      message: "I'm a teapot",
    });
  });

  test("an HttpError with a status of 500 or above reaches `server.onError`", async ({
    request,
  }) => {
    const response = await request.get(
      `${WASP_SERVER_URL}/errors/unexpected-http`,
    );

    expect(response.status()).toBe(503);
    expect(await response.json()).toEqual({
      message: "Payments are unavailable",
    });
    const reported = await request.get(`${WASP_SERVER_URL}/errors/reported`);
    expect(await reported.json()).toContainEqual({
      source: "request",
      message: "Payments are unavailable",
    });
  });
});

// In development, the server adds a hidden error's message and stack.
function expectedDevelopmentDetails(message: string) {
  if (!isRunningInDevMode()) {
    return {};
  }
  return {
    data: { message, stack: expect.stringContaining(message) },
  };
}
