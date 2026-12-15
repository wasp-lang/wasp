import { type Page } from "@playwright/test";

// Full Mailcrab API response types can be found here:
// https://github.com/tweedegolf/mailcrab/blob/main/frontend/src/types.rs

interface MailCrabMessageMetadata {
  id: string;
  from: MailCrabAddress;
  to: MailCrabAddress[];
}

interface MailCrabMessage extends MailCrabMessageMetadata {
  text: string;
}

interface MailCrabAddress {
  name?: string;
  email?: string;
}

const MAILCRAB_API_BASE_URL = "http://localhost:1080";

export async function getMailCrabEmailVerificationLink(
  page: Page,
  email: string,
): Promise<string> {
  return getMailCrabLink(page, email, "/email-verification-");
}

export async function getMailCrabPasswordResetLink(
  page: Page,
  email: string,
): Promise<string> {
  return getMailCrabLink(page, email, "/password-reset");
}

/**
 * Finds the first link to `linkPath` in the emails sent to `email`.
 */
async function getMailCrabLink(
  page: Page,
  email: string,
  linkPath: string,
): Promise<string> {
  const mailCrabMessagesMetadata = (
    await getMailCrabMessagesMetadata(page)
  ).filter((message) => message.to.at(0)?.email === email);
  if (mailCrabMessagesMetadata.length === 0) {
    throw new Error(`MailCrab message for email '${email}' not found`);
  }

  for (const mailCrabMessageMetadata of mailCrabMessagesMetadata) {
    const mailCrabMessage = await getMailCrabMessage(
      page,
      mailCrabMessageMetadata.id,
    );

    const link = mailCrabMessage.text
      .match(/https?:\/\/[^\s]+/g)
      ?.find((link) => new URL(link).pathname === linkPath);
    if (link !== undefined) {
      return link;
    }
  }

  throw new Error(
    `No '${linkPath}' link found inside of MailCrab messages for email '${email}'`,
  );
}

async function getMailCrabMessagesMetadata(
  page: Page,
): Promise<MailCrabMessageMetadata[]> {
  const mailCrabMessagesResponse = await page.request.get(
    `${MAILCRAB_API_BASE_URL}/api/messages`,
  );
  return (await mailCrabMessagesResponse.json()) as MailCrabMessageMetadata[];
}

async function getMailCrabMessage(
  page: Page,
  messageId: string,
): Promise<MailCrabMessage> {
  const mailCrabMessageDetailsResponse = await page.request.get(
    `${MAILCRAB_API_BASE_URL}/api/message/${messageId}`,
  );
  return (await mailCrabMessageDetailsResponse.json()) as MailCrabMessage;
}
