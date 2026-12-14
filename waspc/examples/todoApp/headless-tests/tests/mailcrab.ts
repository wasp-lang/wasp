import type { Page } from '@playwright/test'

// Minimal MailCrab REST client for the headless tests. MailCrab runs locally
// (SMTP on 1025, HTTP API on 1080) and the app's SMTP email sender is pointed at
// it via SMTP_HOST/SMTP_PORT env vars. No real email provider is involved.
const MAILCRAB_API_URL =
  process.env.MAILCRAB_API_URL ?? 'http://localhost:1080'

type MailCrabMessageMetadata = {
  id: string
  to: { email: string; name: string }[]
}

type MailCrabMessage = {
  id: string
  text: string
}

async function getMailCrabMessagesMetadata(
  page: Page,
): Promise<MailCrabMessageMetadata[]> {
  const response = await page.request.get(`${MAILCRAB_API_URL}/api/messages`)
  if (!response.ok()) {
    throw new Error(`MailCrab /api/messages returned ${response.status()}`)
  }
  return response.json()
}

async function getMailCrabMessage(
  page: Page,
  id: string,
): Promise<MailCrabMessage> {
  const response = await page.request.get(`${MAILCRAB_API_URL}/api/message/${id}`)
  if (!response.ok()) {
    throw new Error(`MailCrab /api/message/${id} returned ${response.status()}`)
  }
  return response.json()
}

/**
 * Finds the first link to `linkPath` in the emails sent to `email`.
 */
export async function getMailCrabPasswordResetLink(
  page: Page,
  email: string,
): Promise<string> {
  const messagesMetadata = (await getMailCrabMessagesMetadata(page)).filter(
    (message) => message.to.at(0)?.email === email,
  )
  if (messagesMetadata.length === 0) {
    throw new Error(`MailCrab message for email '${email}' not found`)
  }

  for (const metadata of messagesMetadata) {
    const message = await getMailCrabMessage(page, metadata.id)
    const link = message.text
      .match(/https?:\/\/[^\s]+/g)
      ?.find((candidate) => new URL(candidate).pathname === '/password-reset')
    if (link !== undefined) {
      return link
    }
  }
  throw new Error(`No password reset link found for email '${email}'`)
}
