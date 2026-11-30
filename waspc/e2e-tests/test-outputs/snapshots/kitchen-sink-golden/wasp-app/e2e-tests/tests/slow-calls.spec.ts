import {
  expect,
  test,
  type APIRequestContext,
  type Page,
} from "@playwright/test";
import { WASP_SERVER_URL } from "../playwright.config";

test.describe("slow calls", () => {
  test("an Action call doesn't time out by default", async ({
    page,
    request,
  }) => {
    // Lets us skip past ky's former 10-second default timeout.
    await page.clock.install();
    await page.goto("/slow-calls");

    await page.getByRole("button", { name: "Call without a timeout" }).click();
    await page.clock.fastForward("00:11");

    await expect(page.getByTestId("result")).toHaveText("Finished");
    await expectServerCallState(page, request, "finished");
  });

  test("an Action call fails after its timeout", async ({ page }) => {
    await page.goto("/slow-calls");

    await page.getByRole("button", { name: "Call with a timeout" }).click();

    await expect(page.getByTestId("result")).toHaveText("TimeoutError");
  });
});

async function expectServerCallState(
  page: Page,
  request: APIRequestContext,
  state: string,
) {
  const callId = await page.getByTestId("call-id").textContent();
  await expect
    .poll(async () => {
      const response = await request.get(
        `${WASP_SERVER_URL}/slow-calls/${callId}`,
      );
      return (await response.json()).state;
    })
    .toBe(state);
}
