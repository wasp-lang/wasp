---
title: "Supabase: use a managed PostgreSQL database with Wasp"
sidebar_label: Supabase
description: Create a Supabase project, connect a Wasp app with a direct or session-mode connection string, and disable the Data API to keep Prisma-created tables private.
---

# Supabase

[Supabase](https://supabase.com/) provides managed PostgreSQL databases. Wasp only needs a PostgreSQL connection string, so you can use Supabase as your app's production database by setting `DATABASE_URL` on your server.

## Disable the Supabase Data API first

:::danger Keep Prisma-created tables private

Wasp manages your database schema and migrations with Prisma. Prisma creates tables without enabling Row Level Security (RLS). Supabase enables its Data API by default, and in the `public` schema new tables are accessible to the Data API roles by default. A table created by Prisma with no RLS can therefore be readable or writable through the Data API with your project's anon key.

If you don't use the Supabase Data API, turn it off in your Supabase project's dashboard settings before pointing Wasp at the database.

If you do need the Data API, enable RLS on every table Wasp creates and add the policies your app needs, or change the default privileges for new tables in the `public` schema. Do this before exposing the project.

:::

## Connect Wasp to Supabase

1. Create a Supabase project.
2. In the Supabase dashboard, open the project's connection settings and copy a PostgreSQL connection string:
   - Use the **direct connection** (port `5432`) when your server can reach it. This is the simplest option and works for both queries and migrations.
   - If your server can only reach IPv4 addresses and the direct connection is IPv6-only, use the **session-mode pooler** connection string instead. It supports migrations too.
   - Do **not** use the transaction-mode pooler for Wasp's `DATABASE_URL`: Wasp runs migrations when the server starts, and migrations can't run through a transaction-mode pooler. See [Connection poolers](../../../deployment/database.md#connection-poolers) for details.
3. Set `DATABASE_URL` to the connection string in your server's environment variables. See [Environment variables](../../../deployment/env-vars.md) for where to set it for your deployment method.
4. Deploy the app or start the server as usual. Wasp applies pending Prisma migrations on server startup.

Copy the connection string from the Supabase dashboard rather than constructing it by hand, and replace the password placeholder with your database password (percent-encoding special characters if needed).
