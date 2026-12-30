---
title: "Connect to your production database: SQL shell and Database Studio"
sidebar_label: Connect to Production
description: Open a SQL shell or Prisma Studio on your Wasp app's production database on Fly.io, Railway, Heroku, Render, Supabase, Neon, or any PostgreSQL host, and change data safely.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Connect to your production database

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26", "hosting providers": new Date("2026-12-16") }} />

This guide shows you how to connect to your app's production database, so you can look at its data or change it by hand, for example to debug a failed migration or [respond to a security incident](../../security/responding-to-an-incident.md).

There are two ways in. A **SQL shell** (or your provider's SQL editor) lets you run queries directly. A **connection string** lets you use other tools, like [Database Studio](#open-database-studio) or `pg_dump`. Find your provider below to see how to get each.

:::warning Working with production data
Changes to production data apply immediately, and can be hard to undo. Double-check that you're connected to the right app, environment, and database. If you only need to look at data, use a read-only account. Before you change anything, read [Change data safely](#change-data-safely).
:::

Most of the commands below need your provider's CLI, installed and signed in. Except on Fly.io, where the shell runs on Fly's side, you also need [`psql`](https://www.postgresql.org/docs/current/app-psql.html) installed locally.

## Providers

### Fly.io {#flyio}

`wasp deploy fly` creates an [unmanaged Postgres app](https://docs.fly.io/unmanaged-postgres/connecting/connecting-with-flyctl) for your database, and the steps below are for that. If you use [Fly Managed Postgres](https://docs.fly.io/postgres), follow [Fly's connection guide](https://docs.fly.io/postgres/create-and-connect).

The examples below use an app deployed as `my-wasp-app`, so replace that with your app's name. Wasp names the Postgres app `my-wasp-app-db`, and the database inside it is named after your server app, with underscores instead of dashes: `my_wasp_app_server`.

#### SQL shell

```bash
fly postgres connect -a my-wasp-app-db -d my_wasp_app_server
```

If you're not sure about the database name, leave out `-d my_wasp_app_server`. Then, once you're connected, type `\l` to list the databases, and `\c <db-name>` to switch to yours.

#### Connection string

Your Fly database is only reachable from inside Fly's private network. To use it from your computer, you need the connection string your server uses, and a tunnel to the database.

1. Print the connection string. Fly stored it in your server app's `DATABASE_URL` when it attached the database:

   ```bash
   fly ssh console -a my-wasp-app-server -C "printenv DATABASE_URL"
   ```

2. Open a tunnel to the database, on local port `15432` so it doesn't clash with a local development database. Keep it running in its own terminal while you work:

   ```bash
   fly proxy 15432:5432 -a my-wasp-app-db
   ```

3. The connection string points to a host inside Fly's network, so replace its host and port (between the `@` and the next `/`) with the tunnel's address, `127.0.0.1:15432`. For example:

   ```diff
   - postgres://my_wasp_app_server:<password>@my-wasp-app-db.flycast:5432/my_wasp_app_server?sslmode=disable
   + postgres://my_wasp_app_server:<password>@127.0.0.1:15432/my_wasp_app_server?sslmode=disable
   ```

When you're done, press `Ctrl+C` in the tunnel's terminal to close it.

### Railway {#railway}

Run these commands from a directory [linked to your Railway project](https://docs.railway.com/cli/link). `wasp deploy railway` names the database service `Postgres`, so change that, and the environment name, if yours are different.

#### SQL shell

```bash
railway connect Postgres --environment production
```

#### Connection string

With `--tunnel-only`, [`railway connect`](https://docs.railway.com/cli/connect) opens a tunnel to your database instead of a shell, and prints a connection string you can use with other tools:

```bash
railway connect Postgres --environment production --tunnel-only
```

Keep it running in its own terminal while you work, and press `Ctrl+C` to close the tunnel when you're done.

### Heroku {#heroku}

Replace `my-wasp-app` with your Heroku app's name.

#### SQL shell

Use the [command for your database plan](https://devcenter.heroku.com/articles/managing-heroku-postgres-using-cli#data-pg-psql-and-pg-psql):

- Advanced plans: `heroku data:pg:psql DATABASE_URL -a my-wasp-app`
- All other plans: `heroku pg:psql -a my-wasp-app`

#### Connection string

Print the connection string your Wasp server uses:

```bash
heroku config:get DATABASE_URL -a my-wasp-app
```

### Render {#render}

In the Render dashboard, open your database's _Info_ page and find its [external connection details](https://render.com/docs/postgresql-creating-connecting#external-connections).

#### SQL shell

Run the _PSQL Command_ in your terminal.

#### Connection string

Copy the _External Database URL_.

### Supabase {#supabase}

#### SQL shell

Use the _SQL Editor_ in your production project's dashboard.

#### Connection string

Click _Connect_ and choose _Direct connection_ to get a [connection string](https://supabase.com/docs/guides/database/connecting-to-postgres). If your network doesn't support IPv6, choose _Session pooler_ instead. Replace `[YOUR-DATABASE-PASSWORD]` with your database password, percent-encoding any special characters.

### Neon {#neon}

#### SQL shell

Use the _SQL Editor_ in the Neon console, with your production branch and database selected.

#### Connection string

Click _Connect_, select your production branch, compute, database, and role, and turn off _Connection pooling_ to get a [direct connection string](https://neon.com/docs/connect/connect-from-any-app).

### Other providers {#other-providers}

#### SQL shell

Use your provider's SQL editor if it has one, or [open `psql`](#run-sql-statements) with the connection string below.

#### Connection string

Use a direct PostgreSQL connection string from your provider. If your server's `DATABASE_URL` points to a private host that your computer can't reach, follow your provider's instructions to open a tunnel first.

## Run SQL statements {#run-sql-statements}

If you have a connection string, open a SQL shell with:

```bash
psql '<connection-string>'
```

:::tip Keep passwords out of your shell history
Commands you type end up in your shell's history, connection string and password included. To avoid that in Bash or Zsh, run `read -rs db_url`, paste the connection string, and press Enter (the terminal won't show what you paste). Then use `"$db_url"` instead of `'<connection-string>'` in the commands on this page, and run `unset db_url` when you're done.
:::

Wasp creates a table for each entity, named exactly like the entity. PostgreSQL lowercases names that aren't quoted, so put table and column names in double quotes. For example, if your app uses Wasp auth:

```sql
SELECT "expiresAt" FROM "Session" LIMIT 10;
```

To exit `psql`, type `\q`.

## Open Database Studio {#open-database-studio}

To browse and edit your data in a web interface, run [<InlineWaspCommand command="wasp db studio" />](../../../advanced/cli.md) from your project directory, with `DATABASE_URL` set to your production connection string just for that command:

```shell auto-cli
DATABASE_URL='<connection-string>' wasp db studio
```

Avoid putting the production URL in `.env.server`. It's easy to forget it there, and then run <InlineWaspCommand command="wasp dev" /> or <InlineWaspCommand command="wasp db migrate-dev" /> against production by accident.

Database Studio only shows the models in your Prisma schema. To look at other tables, like `_prisma_migrations`, [run SQL](#run-sql-statements) instead.

## Change data safely {#change-data-safely}

**Back up your database first.** Take a snapshot with your provider, or run [`pg_dump`](https://www.postgresql.org/docs/current/app-pgdump.html) from a private directory outside your project:

```bash
pg_dump '<connection-string>' --format=custom --file=backup.dump
```

:::warning Match your database's version
Use a `pg_dump` with the same major version of PostgreSQL as your database. An older `pg_dump` refuses to back it up, and a newer one can create a backup that fails to restore into it. Compare `pg_dump --version` with the result of `SHOW server_version;` on your database.
:::

Check that the backup worked before you continue. It contains your users' personal data and password hashes, so keep it somewhere only you can access, and delete it when you no longer need it.

**Run each `UPDATE` or `DELETE` in a [transaction](https://www.postgresql.org/docs/current/tutorial-transactions.html)**, so you can check what it did before you save it. This only works in `psql`, as the Database Studio saves edits immediately.

1. Run `BEGIN;` to start the transaction. Keep the same `psql` session open until you finish.
2. Preview the rows you're about to change, with a `SELECT` that uses the same `WHERE` clause. For example, to check one account's sessions (note that `Session.userId` holds the account's `Auth.id`, not its `User.id`):

   ```sql
   SELECT "expiresAt" FROM "Session" WHERE "userId" = '<auth-id>';
   ```

3. If those are the rows you meant, run your `UPDATE` or `DELETE`. `psql` prints how many rows it changed: for example, `DELETE 3` means it deleted three rows.
4. If the count is right, run `COMMIT;` to save the changes. If anything looked wrong along the way, run `ROLLBACK;` to undo them instead.
