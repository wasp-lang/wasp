---
title: "Connect to your production database: SQL shell and Database Studio"
sidebar_label: Connect to Production
description: Open a SQL shell or Prisma Studio on your Wasp app's production database on Fly.io, Railway, Heroku, Render, Supabase, Neon, or any PostgreSQL host, and change data safely.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Connect to your production database

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26" }} />

To run a query, open a SQL shell or your provider's SQL editor. To browse tables in [Database Studio](#open-database-studio) or make a backup with `pg_dump`, get a connection string.

[Fly.io](#flyio) · [Railway](#railway) · [Heroku](#heroku) · [Render](#render) · [Supabase](#supabase) · [Neon](#neon) · [Other providers](#other-providers)

:::warning Working with production data
Check that you've selected the right app, environment and database. If you only need to inspect data, use a read-only account. Before you edit or delete anything, read [Change data safely](#change-data-safely).
:::

If you use a provider's CLI, sign in first. Install [`psql`](https://www.postgresql.org/docs/current/app-psql.html) locally for Railway, Heroku, Render or a direct connection. Fly's SQL shell runs remotely.

## Fly.io {#flyio}

`wasp deploy fly` creates an [unmanaged Postgres app](https://docs.fly.io/unmanaged-postgres/connecting/connecting-with-flyctl). If you use [Fly Managed Postgres](https://docs.fly.io/postgres), follow Fly's instructions instead.

For example, if you deployed `my-wasp-app`, the Postgres app is `my-wasp-app-db`. The database inside it takes the server app's name with dashes replaced by underscores: `my_wasp_app_server`.

### SQL shell

```bash
fly postgres connect -a my-wasp-app-db -d my_wasp_app_server
```

If you don't know the database name, omit `-d my_wasp_app_server`. Run `\l` to list databases, then `\c <db-name>` to switch to yours.

### Connection string

1. Get the connection string from your server app:

   ```bash
   fly ssh console -a my-wasp-app-server -C "printenv DATABASE_URL"
   ```

2. Open a tunnel to the Postgres app. Keep it running while you work in another terminal.

   ```bash
   fly proxy 15432:5432 -a my-wasp-app-db
   ```

3. In your local copy of the connection string, replace the host and port between `@` and the next `/` with `127.0.0.1:15432`. Leave the rest unchanged. Press `Ctrl+C` in the tunnel terminal when you're done.

## Railway {#railway}

Run these commands from a directory [linked to your Railway project](https://docs.railway.com/cli/link). `wasp deploy railway` names the database service `Postgres`. Substitute your service and environment names if they differ.

### SQL shell

```bash
railway connect Postgres --environment production
```

### Connection string

```bash
railway connect Postgres --environment production --tunnel-only
```

Copy the URL that [`railway connect`](https://docs.railway.com/cli/connect) prints. Keep the tunnel running while you work in another terminal. Press `Ctrl+C` to close it when you're done.

## Heroku {#heroku}

Replace `my-wasp-app` with your Heroku app name. To open a SQL shell, use the [command for your database plan](https://devcenter.heroku.com/articles/managing-heroku-postgres-using-cli#data-pg-psql-and-pg-psql):

- Advanced: `heroku data:pg:psql DATABASE_URL -a my-wasp-app`
- All other plans: `heroku pg:psql -a my-wasp-app`

To get the connection string your Wasp server uses, run:

```bash
heroku config:get DATABASE_URL -a my-wasp-app
```

## Render {#render}

Open your database's _Info_ page in the Render dashboard and find the [external connection details](https://render.com/docs/postgresql-creating-connecting#external-connections).

Run the _PSQL Command_ in your terminal to open a SQL shell, or copy the external URL for Database Studio or `pg_dump`.

## Supabase {#supabase}

To run SQL, open the _SQL Editor_ in your production project's dashboard.

For the [connection string](https://supabase.com/docs/guides/database/connecting-to-postgres), click _Connect_ and choose _Direct connection_. If you can't connect over IPv6, choose _Session pooler_. Replace `[YOUR-DATABASE-PASSWORD]` with your database password, percent-encoding any special characters.

## Neon {#neon}

To run SQL, open the _SQL Editor_ in the Neon console and select your production branch and database.

For a [direct connection string](https://neon.com/docs/connect/connect-from-any-app), click _Connect_. Select your production branch, compute, database and role, then turn off _Connection pooling_.

## Other providers {#other-providers}

Get a direct PostgreSQL connection string from your provider. If your server's `DATABASE_URL` points to a private host, follow your provider's instructions to open a tunnel from your computer. Then [open a SQL shell](#run-sql-statements) or [Database Studio](#open-database-studio).

## Run SQL statements

If you have a connection string instead of an open SQL shell, run:

```bash
psql '<connection-string>'
```

:::tip Keep passwords out of your shell history
In Bash or Zsh, run `read -rs db_url`, paste the connection string and press Enter. The terminal won't show what you paste. Use `"$db_url"` instead of `'<connection-string>'` in these commands, then run `unset db_url` when you're done.
:::

PostgreSQL lowercases unquoted names. Use double quotes for mixed-case table and column names. For example, if your app uses Wasp auth, you can check when sessions expire:

```sql
SELECT "expiresAt" FROM "Session" LIMIT 10;
```

In `psql`, type `\q` to exit.

## Open Database Studio {#open-database-studio}

From your project directory, set `DATABASE_URL` for just the [`wasp db studio`](../../../advanced/cli.md) command:

```bash
DATABASE_URL='<connection-string>' wasp db studio
```

Don't put the production URL in `.env.server`. You could accidentally run `wasp start` or `wasp db migrate-dev` against production.

Database Studio only shows models in your generated Prisma schema. To inspect `_prisma_migrations`, [run SQL](#run-sql-statements) instead.

## Change data safely {#change-data-safely}

Back up your database first. Take a snapshot with your provider or run [`pg_dump`](https://www.postgresql.org/docs/current/app-pgdump.html) from a private directory outside your project:

```bash
pg_dump '<connection-string>' --format=custom --file=backup.dump
```

Check that the backup succeeded. It can contain personal data and password hashes, so restrict access to it and delete it when you no longer need it.

For an `UPDATE` or `DELETE`, use a [transaction](https://www.postgresql.org/docs/current/tutorial-transactions.html) in `psql`. You can't roll back edits you saved in Database Studio this way.

1. Run `BEGIN;` and keep the same `psql` session open.
2. Preview the rows with a `SELECT` using the same `WHERE` clause as your change. For example, to check one account's sessions, use its `Auth.id`, not its `User.id`:

   ```sql
   SELECT "expiresAt" FROM "Session" WHERE "userId" = '<auth-id>';
   ```

3. If the rows match what you intended, run your `UPDATE` or `DELETE`. Check the row count `psql` prints. For example, `DELETE 3` means it deleted three rows.
4. Run `COMMIT;` to save the changes only if the count is right. If anything looks wrong at any step, run `ROLLBACK;` instead.
