import { expect, test } from '@playwright/test'
import { generateRandomCredentials, performSignup } from './helpers'
import { getMailCrabPasswordResetLink } from './mailcrab'

// Wasp signs several kinds of tokens with the same JWT secret. Each kind must
// only be accepted by the flow it was made for.
//
// Needs a MailCrab that the app sends its emails to. Skipped without one.
const WASP_SERVER_URL = process.env.WASP_SERVER_URL ?? 'http://localhost:3001'
const MAILCRAB_API_URL =
  process.env.MAILCRAB_API_URL ?? 'http://localhost:1080'

test.describe('auth tokens', () => {
  test.describe.configure({ mode: 'serial' })

  const credentials = generateRandomCredentials()
  let passwordResetToken: string

  test.beforeAll(async ({ browser }) => {
    const page = await browser.newPage()

    // Skip the whole suite if MailCrab is not running.
    try {
      const probe = await page.request.get(`${MAILCRAB_API_URL}/api/messages`)
      test.skip(!probe.ok(), 'MailCrab not reachable')
    } catch {
      test.skip(true, 'MailCrab not reachable')
    }

    await performSignup(page, credentials)
    await expect(page.locator('body')).toContainText(
      `You've signed up successfully! Check your email for the confirmation link.`,
    )

    const response = await page.request.post(
      `${WASP_SERVER_URL}/auth/email/request-password-reset`,
      { data: { email: credentials.email } },
    )
    expect(response.ok()).toBe(true)

    // Give the email a moment to be delivered to MailCrab.
    await page.waitForTimeout(1500)

    const link = await getMailCrabPasswordResetLink(page, credentials.email)
    passwordResetToken = new URL(link).searchParams.get('token')!
    expect(passwordResetToken).toBeTruthy()

    await page.close()
  })

  test("a password reset token can't be exchanged for a session", async ({
    request,
  }) => {
    const response = await request.post(`${WASP_SERVER_URL}/auth/exchange-code`, {
      data: { code: passwordResetToken },
    })

    expect(response.ok()).toBe(false)
    expect(await response.text()).not.toContain('sessionId')
  })

  test('a password reset token can reset the password', async ({ request }) => {
    const response = await request.post(
      `${WASP_SERVER_URL}/auth/email/reset-password`,
      { data: { token: passwordResetToken, password: '87654321' } },
    )

    expect(response.ok()).toBe(true)
  })
})
