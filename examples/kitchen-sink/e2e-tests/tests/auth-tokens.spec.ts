import { expect, test } from "@playwright/test";
import { WASP_SERVER_URL } from "../playwright.config";
import { setupTestUser } from "./auth";
import { isRunningInDevMode } from "./helpers";
import { getMailCrabPasswordResetLink } from "./mailcrab";

// Wasp signs several kinds of tokens with the same JWT secret. Each kind must
// only be accepted by the flow it was made for.
test.describe("auth tokens", () => {
  // The password reset token is read from Mailcrab, which only runs in build
  // mode. In dev mode there is no Mailcrab (and email is auto-verified), so
  // skip this suite there.
  test.skip(isRunningInDevMode(), "Skipped in dev mode (no Mailcrab)");
  test.describe.configure({ mode: "serial" });

  const credentials = setupTestUser();
  let passwordResetToken: string;

  test.beforeAll(async ({ browser }) => {
    const page = await browser.newPage();

    const response = await page.request.post(
      `${WASP_SERVER_URL}/auth/email/request-password-reset`,
      { data: { email: credentials.email } },
    );
    expect(response.ok()).toBe(true);

    // Wait for the email to be sent
    await page.waitForTimeout(1000);

    const link = await getMailCrabPasswordResetLink(page, credentials.email);
    passwordResetToken = new URL(link).searchParams.get("token")!;
    expect(passwordResetToken).toBeTruthy();

    await page.close();
  });

  test("a password reset token can't be exchanged for a session", async ({
    request,
  }) => {
    const response = await request.post(
      `${WASP_SERVER_URL}/auth/exchange-code`,
      {
        data: { code: passwordResetToken },
      },
    );

    expect(response.ok()).toBe(false);
    expect(await response.text()).not.toContain("sessionId");
  });

  test("a password reset token can reset the password", async ({ request }) => {
    const response = await request.post(
      `${WASP_SERVER_URL}/auth/email/reset-password`,
      { data: { token: passwordResetToken, password: "87654321" } },
    );

    expect(response.ok()).toBe(true);
  });
});
