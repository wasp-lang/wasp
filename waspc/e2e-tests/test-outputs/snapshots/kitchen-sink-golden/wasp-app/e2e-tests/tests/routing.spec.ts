import { expect, test } from "@playwright/test";

test.describe("requests that no route handles", () => {
  for (const [method, path] of [
    ["POST", "/auth/unknown"],
    ["GET", "/operations"],
    ["POST", "/operations/unknown"],
    ["GET", "/mcp-app/unknown"],
    ["POST", "/unknown"],
  ]) {
    test(`${method} ${path} gets a JSON 404`, async ({ request }) => {
      const response = await request.fetch(path, { method });

      expect(response.status()).toBe(404);
      expect(await response.json()).toEqual({ message: "Not Found" });
    });
  }

  // Pages can share `/auth` with Wasp's auth routes.
  for (const path of [
    "/unknown",
    "/authors",
    "/api/unknown",
    "/auth/unknown",
  ]) {
    test(`GET ${path} gets the app's page`, async ({ request }) => {
      const response = await request.get(path);

      expect(response.status()).toBe(200);
      expect(response.headers()["content-type"]).toContain("text/html");
    });
  }
});
