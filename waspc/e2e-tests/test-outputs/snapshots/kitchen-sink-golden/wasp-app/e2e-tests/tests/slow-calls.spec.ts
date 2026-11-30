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
