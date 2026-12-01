import { expect, test } from "@playwright/test";

test.describe("slow calls", () => {
  test("an Action call fails after its timeout, and the server's signal aborts", async ({
    page,
    request,
  }) => {
    await page.goto("/slow-calls");

    await page.getByRole("button", { name: "Call with a timeout" }).click();

    await expect(page.getByTestId("result")).toHaveText("TimeoutError");
    await expectServerCallState(page, request, "aborted");
  });

  test("cancelling an Action call aborts the server's signal", async ({
    page,
    request,
  }) => {
    await page.goto("/slow-calls");

    await page.getByRole("button", { name: "Call cancellably" }).click();
    await expectServerCallState(page, request, "running");
    await page.getByRole("button", { name: "Cancel the call" }).click();

    await expect(page.getByTestId("result")).toHaveText("AbortError");
    await expectServerCallState(page, request, "aborted");
  });
});
