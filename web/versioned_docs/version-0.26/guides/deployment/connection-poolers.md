---
title: "Connection poolers: use a pooled database URL with Wasp"
sidebar_label: Connection Poolers
description: Send your Wasp server's database queries through a connection pooler (Supabase, Neon, PgBouncer...) while migrations keep using a direct connection.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Connection poolers

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26" }} />

This guide shows you how to send your Wasp server's database queries through a connection pooler, while migrations keep using a direct connection to the database.

Wasp doesn't have built-in support for a separate migration URL yet, so this setup needs a few manual steps. Before you follow it, read [Connection poolers](../../deployment/database.md#connection-poolers) in the database docs: for most apps, using the direct connection string for everything is simpler and works just as well.

## When you need this

Use a pooled connection for the server's queries when:

- Your server runs on a serverless platform, where each request can start a new server instance with its own connections.
- You run more server instances than your database provider allows direct connections for.

## How it works

Your database provider gives you two connection strings. You'll put each one in its own env variable in your production environment:

- The **pooled** connection string (usually `DATABASE_URL`). The Wasp server uses it for all its queries. Copy it from your provider's Prisma instructions, since some poolers need extra parameters. For example, [Supabase's transaction-mode pooler](https://supabase.com/docs/guides/database/prisma) needs `?pgbouncer=true` at the end.
- The **direct** connection string (usually `DIRECT_URL`). Only the command that applies migrations uses it, by running with `DATABASE_URL` set to the value of `DIRECT_URL`. If your host can't reach the direct connection (for example, Supabase's is IPv6-only unless you enable their IPv4 add-on), use the provider's session-mode pooler connection string here instead: it also supports migrations.

:::caution Don't add `directUrl` to your Prisma schema

Many providers' Prisma guides also tell you to add `directUrl = env("DIRECT_URL")` to the `datasource` block in `schema.prisma`. Skip that step. Wasp doesn't set `DIRECT_URL` in development, so `wasp start` and the `wasp db` commands would fail.

:::

In development, nothing changes: keep using the [dev database](../../features/data/databases.md#connecting-to-a-database) as usual, with a single `DATABASE_URL`.

## Applying migrations with the direct connection

In production, Wasp applies pending migrations with the `db-migrate-prod` script of the built server app (in `.wasp/out/server`). That script uses `DATABASE_URL`, so you need to run it with `DATABASE_URL` set to the direct connection string. How you do that depends on how you deploy your server.

### With the generated Dockerfile

Most deployment methods, including Wasp Deploy and our self-hosted guides, use the [Dockerfile that Wasp generates](../../deployment/methods/overview.md#customizing-the-dockerfile). Its server applies migrations every time it starts, using its own `DATABASE_URL`.

To change that, create a `Dockerfile` in your project's root directory with the following content. Wasp appends it to the end of the generated Dockerfile, so it becomes part of the server's final build stage:

```dockerfile title="Dockerfile"
ENTRYPOINT ["sh", "-c", "DATABASE_URL=$DIRECT_URL npm run db-migrate-prod && exec npm run start"]
```

This replaces the command that starts the server. It applies the migrations with `DIRECT_URL`, and then starts the server, which uses the pooled `DATABASE_URL`. If `DIRECT_URL` isn't set, the migrations fail and the server doesn't start.

Then, set both `DATABASE_URL` and `DIRECT_URL` in your server's production environment.

:::note
The generated Dockerfile can change in future Wasp versions. After you upgrade Wasp, run `wasp dockerfile` to check that your `ENTRYPOINT` still matches the generated one, apart from the `DATABASE_URL` override.
:::

### With a build or release command you control

Some platforms let you run your own command when you deploy, for example a build or release step. Run the migrations there, with the direct connection string:

```bash
cd .wasp/out/server && DATABASE_URL=$DIRECT_URL npm run db-migrate-prod
```

Then, if your platform has a start command, change it too. The usual one, `npm run start-production`, will try to apply migrations again. Instead, you should use this, which only starts the server:

```bash
cd .wasp/out/server && NODE_ENV=production npm run start
```

Our [Vercel guide](./cloud-providers/vercel.md) uses this approach, with `POSTGRES_URL_NON_POOLING` (Supabase's session-mode pooler, which Vercel's Supabase integration provides) as the connection string for migrations.
