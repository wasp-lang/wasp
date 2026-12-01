import { expect, test } from "@playwright/test";

test.describe("slow calls", () => {
  test("an Action call fails after its timeout", async ({ page }) => {
    await page.goto("/slow-calls");

    await page.getByRole("button", { name: "Call with a timeout" }).click();

    await expect(page.getByTestId("result")).toHaveText("TimeoutError");
  });
});
