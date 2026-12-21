import { expect, test } from "@playwright/test";

test.describe("requests that no route handles", () => {
  for (const [method, path] of [
    ["GET", "/api/unknown"],
    ["POST", "/api/operations/unknown"],
    ["POST", "/unknown"],
    // The health check was here before the server's routes moved under `/api`.
    ["GET", "/up"],
  ]) {
    test(`${method} ${path} gets a JSON 404`, async ({ request }) => {
      const response = await request.fetch(path, { method });

      expect(response.status()).toBe(404);
      expect(await response.json()).toEqual({ message: "Not Found" });
    });
  }

  test("GET outside of `/api` gets the app's page", async ({ request }) => {
    const response = await request.get("/unknown");

    expect(response.status()).toBe(200);
    expect(response.headers()["content-type"]).toContain("text/html");
  });
});
