/**
 * Prisma configuration for the server.
 *
 * This file configures **only** the Prisma CLI, for running commands like
 * migrations. This **doesn't** affect the runtime's Prisma Client
 * configuration, which only reads the existing Prisma schema. Prisma Studio
 * also ignores it, and connects with `DATABASE_URL`.
 */

// With a config file, Prisma stops loading `.env` files by itself, so we load
// the server's `.env` here, same as the server does.
import "./loadDotEnv.cjs";

// `DIRECT_URL` lets the CLI connect to the database directly when the app
// connects through a connection pooler (e.g. PgBouncer, Supabase, Neon). This
// is needed for running migrations.
const url = process.env.DIRECT_URL ?? process.env.DATABASE_URL;

// We sometimes run commands without any url, like `prisma generate`. In those
// cases, we leave the config empty, as Prisma requires this config to be
// all-or-nothing.
export default url ? { engine: "classic", datasource: { url } } : {};
