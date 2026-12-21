import { expect, test } from "@playwright/test";
import { WASP_APP_URL } from "../playwright.config";

test.describe("liveness check", () => {
  test("the server answers the liveness check", async ({ request }) => {
    const response = await request.get(`${WASP_APP_URL}/api/up`);

    expect(response.status()).toBe(200);
    expect(await response.json()).toEqual({ status: "ok" });
  });
});
