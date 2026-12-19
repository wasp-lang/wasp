import type { SentMessageInfo, EmailFromField } from '@wasp/server'
export { type EmailProvider, type SMTPEmailProvider, type SendGridProvider, type MailgunEmailProvider, type ResendEmailProvider, type DummyEmailProvider, type SentMessageInfo, type EmailFromField } from '@wasp/server'

// PUBLIC API
export type EmailSender = {
  send: (email: Email) => Promise<SentMessageInfo>;
};

// PUBLIC API
export type Email = {
  from?: EmailFromField;
  to: string;
  subject: string;
  text: string;
  html: string;
};
