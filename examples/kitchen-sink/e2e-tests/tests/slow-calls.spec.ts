import { expect, test, type Route } from "@playwright/test";

test.describe("slow calls", () => {
  test("an Action call doesn't time out by default", async ({ page }) => {
    await page.clock.install();
    await page.goto("/slow-calls");

    // We hold the request so the client is still waiting for the response
    // when we jump the clock. A client-side timeout starts before the request
    // is sent, so it would fire during the jump.
    const heldRoute = Promise.withResolvers<Route>();
    await page.route("**/operations/slow-call", (route) =>
      heldRoute.resolve(route),
    );

    await page.getByRole("button", { name: "Call without a timeout" }).click();
    const route = await heldRoute.promise;
    await page.clock.fastForward("24:00:00");
    await route.continue();

    await expect(page.getByTestId("result")).toHaveText("Finished");
  });

  test("an Action call fails after its timeout", async ({ page }) => {
    await page.goto("/slow-calls");

    await page.getByRole("button", { name: "Call with a timeout" }).click();

    await expect(page.getByTestId("result")).toHaveText("TimeoutError");
  });
});
