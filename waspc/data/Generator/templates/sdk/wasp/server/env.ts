{{={= =}=}}
import * as z from "zod"
import { ensureEnvSchema } from "@wasp/lib-sdk-core"
import type { FromRegister } from "../types/register";
{=# envValidationSchema.isDefined =}
{=& envValidationSchema.importStatement =}
{=/ envValidationSchema.isDefined =}

export type RegisteredServerEnvValidationSchema = FromRegister<"serverEnvValidationSchema", z.ZodObject<{}>>;
type UserServerEnvSchema = RegisteredServerEnvValidationSchema;

{=# envValidationSchema.isDefined =}
const userServerEnvSchema: UserServerEnvSchema = {= envValidationSchema.importIdentifier =};
{=/ envValidationSchema.isDefined =}
{=^ envValidationSchema.isDefined =}
const userServerEnvSchema: UserServerEnvSchema = z.object({});
{=/ envValidationSchema.isDefined =}

const waspCommonServerEnvSchema = z.object({
  {= serverPortEnvVarName =}: z.coerce.number({
    error: '{= serverPortEnvVarName =} is required and must be a number',
  }),
  {= databaseUrlEnvVarName =}: z.string({
    error: '{= databaseUrlEnvVarName =} is required',
  }),
  PG_BOSS_NEW_OPTIONS: z.string().optional(),
  {=# isEmailSenderEnabled =}
  {=# enabledEmailSenders.isSmtpProviderEnabled =}
  SMTP_HOST: z.string({
    error: getRequiredEnvVarErrorMessage('SMTP email sender', 'SMTP_HOST'),
  }),
  SMTP_PORT: z.coerce.number({
    error: getRequiredEnvVarErrorMessage('SMTP email sender', 'SMTP_PORT'),
  }),
  SMTP_USERNAME: z.string({
    error: getRequiredEnvVarErrorMessage('SMTP email sender', 'SMTP_USERNAME'),
  }),
  SMTP_PASSWORD: z.string({
    error: getRequiredEnvVarErrorMessage('SMTP email sender', 'SMTP_PASSWORD'),
  }),
  {=/ enabledEmailSenders.isSmtpProviderEnabled =}
  {=# enabledEmailSenders.isSendGridProviderEnabled =}
  SENDGRID_API_KEY: z.string({
    error: getRequiredEnvVarErrorMessage('SendGrid email sender', 'SENDGRID_API_KEY'),
  }),
  {=/ enabledEmailSenders.isSendGridProviderEnabled =}
  {=# enabledEmailSenders.isMailgunProviderEnabled =}
  MAILGUN_API_KEY: z.string({
    error: getRequiredEnvVarErrorMessage('Mailgun email sender', 'MAILGUN_API_KEY'),
  }),
  MAILGUN_DOMAIN: z.string({
    error: getRequiredEnvVarErrorMessage('Mailgun email sender', 'MAILGUN_DOMAIN'),
  }),
  MAILGUN_API_URL: z.string().optional(),
  {=/ enabledEmailSenders.isMailgunProviderEnabled =}
  {=# enabledEmailSenders.isResendProviderEnabled =}
  RESEND_API_KEY: z.string({
    error: getRequiredEnvVarErrorMessage('Resend email sender', 'RESEND_API_KEY'),
  }),
  {=/ enabledEmailSenders.isResendProviderEnabled =}
  {=/ isEmailSenderEnabled =}
  SKIP_EMAIL_VERIFICATION_IN_DEV: z
    .enum(['true', 'false'], {
      error: 'SKIP_EMAIL_VERIFICATION_IN_DEV must be either "true" or "false"',
    })
    .default('false')
    .transform((value) => value === 'true'),
  {=# isAuthEnabled =}
  {=# enabledAuthProviders.isGoogleAuthEnabled =}
  GOOGLE_CLIENT_ID: z.string({
    error: getRequiredEnvVarErrorMessage('Google auth provider', 'GOOGLE_CLIENT_ID'),
  }),
  GOOGLE_CLIENT_SECRET: z.string({
    error: getRequiredEnvVarErrorMessage('Google auth provider', 'GOOGLE_CLIENT_SECRET'),
  }),
  {=/ enabledAuthProviders.isGoogleAuthEnabled =}
  {=# enabledAuthProviders.isGitHubAuthEnabled =}
  GITHUB_CLIENT_ID: z.string({
    error: getRequiredEnvVarErrorMessage('GitHub auth provider', 'GITHUB_CLIENT_ID'),
  }),
  GITHUB_CLIENT_SECRET: z.string({
    error: getRequiredEnvVarErrorMessage('GitHub auth provider', 'GITHUB_CLIENT_SECRET'),
  }),
  {=/ enabledAuthProviders.isGitHubAuthEnabled =}
  {=# enabledAuthProviders.isSlackAuthEnabled =}
  SLACK_CLIENT_ID: z.string({
    error: getRequiredEnvVarErrorMessage('Slack auth provider', 'SLACK_CLIENT_ID'),
  }),
  SLACK_CLIENT_SECRET: z.string({
    error: getRequiredEnvVarErrorMessage('Slack auth provider', 'SLACK_CLIENT_SECRET'),
  }),
  {=/ enabledAuthProviders.isSlackAuthEnabled =}
  {=# enabledAuthProviders.isDiscordAuthEnabled =}
  DISCORD_CLIENT_ID: z.string({
    error: getRequiredEnvVarErrorMessage('Discord auth provider', 'DISCORD_CLIENT_ID'),
  }),
  DISCORD_CLIENT_SECRET: z.string({
    error: getRequiredEnvVarErrorMessage('Discord auth provider', 'DISCORD_CLIENT_SECRET'),
  }),
  {=/ enabledAuthProviders.isDiscordAuthEnabled =}
  {=# enabledAuthProviders.isKeycloakAuthEnabled =}
  KEYCLOAK_CLIENT_ID: z.string({
    error: getRequiredEnvVarErrorMessage('Keycloak auth provider', 'KEYCLOAK_CLIENT_ID'),
  }),
  KEYCLOAK_CLIENT_SECRET: z.string({
    error: getRequiredEnvVarErrorMessage('Keycloak auth provider', 'KEYCLOAK_CLIENT_SECRET'),
  }),
  KEYCLOAK_REALM_URL:
    z.string({
      error: getRequiredEnvVarErrorMessage('Keycloak auth provider', 'KEYCLOAK_REALM_URL'),
    })
    .pipe(
      z.url({
        error: 'KEYCLOAK_REALM_URL must be a valid URL',
      })
    ),
  {=/ enabledAuthProviders.isKeycloakAuthEnabled =}
  {=# enabledAuthProviders.isMicrosoftAuthEnabled =}
  MICROSOFT_TENANT_ID: z.string({
    error: getRequiredEnvVarErrorMessage('Microsoft auth provider', 'MICROSOFT_TENANT_ID'),
  }),
  MICROSOFT_CLIENT_ID: z.string({
    error: getRequiredEnvVarErrorMessage('Microsoft auth provider', 'MICROSOFT_CLIENT_ID'),
  }),
  MICROSOFT_CLIENT_SECRET: z.string({
    error: getRequiredEnvVarErrorMessage('Microsoft auth provider', 'MICROSOFT_CLIENT_SECRET'),
  }),
  {=/ enabledAuthProviders.isMicrosoftAuthEnabled =}
  {=/ isAuthEnabled =}
});

const serverUrlSchema =
  z.string({
    error: '{= serverUrlEnvVarName =} is required',
  })
  .pipe(
    z.url({
      error: '{= serverUrlEnvVarName =} must be a valid URL',
    })
  )

const clientUrlSchema =
  z.string({
    error: '{= clientUrlEnvVarName =} is required',
  })
  .pipe(
    z.url({
      error: '{= clientUrlEnvVarName =} must be a valid URL',
    })
  )

{=# isAuthEnabled =}
const jwtTokenSchema = z
  .string({
    error: '{= jwtSecretEnvVarName =} is required',
  })
{=/ isAuthEnabled =}

{=# isMcpEnabled =}
const mcpSecretSchema = z
  .string({
    error: '{= mcpSecretEnvVarName =} is required',
  })
  .refine((value) => Buffer.byteLength(value, 'utf8') >= 32, {
    error: '{= mcpSecretEnvVarName =} must be at least 32 bytes long',
  })

{=/ isMcpEnabled =}
// In development, we provide default values for some environment variables
// to make the development process easier.
const waspDevServerEnvSchema = z.object({
  NODE_ENV: z.literal("development"),
  "{= serverUrlEnvVarName =}": serverUrlSchema,
  "{= clientUrlEnvVarName =}": clientUrlSchema,
  {=# isAuthEnabled =}
  "{= jwtSecretEnvVarName =}": jwtTokenSchema
    .default("DEVJWTSECRET"),
  {=/ isAuthEnabled =}
  {=# isMcpEnabled =}
  "{= mcpSecretEnvVarName =}": mcpSecretSchema
    .default("DEV-ONLY-MCP-SECRET-0123456789abcdef"),
  {=/ isMcpEnabled =}
});

const waspProdServerEnvSchema = z.object({
  NODE_ENV: z.literal("production"),
  "{= serverUrlEnvVarName =}": serverUrlSchema,
  "{= clientUrlEnvVarName =}": clientUrlSchema,
  {=# isAuthEnabled =}
  "{= jwtSecretEnvVarName =}": jwtTokenSchema,
  {=/ isAuthEnabled =}
  {=# isMcpEnabled =}
  "{= mcpSecretEnvVarName =}": mcpSecretSchema,
  {=/ isMcpEnabled =}
});

const waspServerEnvSchema = z.discriminatedUnion("NODE_ENV", [
  z.object({...waspCommonServerEnvSchema.shape, ...waspDevServerEnvSchema.shape}),
  z.object({...waspCommonServerEnvSchema.shape, ...waspProdServerEnvSchema.shape}),
]);

type CompleteServerEnvSchema = z.ZodIntersection<UserServerEnvSchema, typeof waspServerEnvSchema>;

const serverEnvSchema: CompleteServerEnvSchema = userServerEnvSchema.and(waspServerEnvSchema);

const defaultNodeEnvValue = waspDevServerEnvSchema.shape.NODE_ENV.value;

// PUBLIC API
export const env: z.infer<CompleteServerEnvSchema> = ensureEnvSchema(
  {
    ...process.env,
    // The client and the server share their address, so setting one is enough.
    "{= serverUrlEnvVarName =}":
      process.env["{= serverUrlEnvVarName =}"] ?? process.env["{= clientUrlEnvVarName =}"],
    "{= clientUrlEnvVarName =}":
      process.env["{= clientUrlEnvVarName =}"] ?? process.env["{= serverUrlEnvVarName =}"],
    // The build replaces this expression with the mode of the build. A built
    // server that runs without `NODE_ENV` must not use the development defaults.
    NODE_ENV: process.env.NODE_ENV ?? defaultNodeEnvValue,
  },
  serverEnvSchema,
);

function getRequiredEnvVarErrorMessage(featureName: string, envVarName: string) {
  return `${envVarName} is required when using ${featureName}`
}
