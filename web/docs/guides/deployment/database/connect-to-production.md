---
title: "Connect to your production database: SQL shell and Database Studio"
sidebar_label: Connect to Production
description: Open a SQL shell or Prisma Studio on your Wasp app's production database on Fly.io, Railway, Heroku, Render, Supabase, Neon, or any PostgreSQL host, and change data safely.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Connect to your production database

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26" }} />

This guide shows you how to connect to your app's production database, so you can inspect its data or run SQL statements on it. You'll need this to debug a failed migration, fix data by hand, or [respond to a security incident](../../security/responding-to-an-incident.md).

:::warning Working with production data
Changes you make to production data apply immediately, and can be hard or impossible to undo. Read [Change data safely](#change-data-safely) before you change anything.
:::

There are two ways to connect:

- **A SQL shell**, to run SQL statements. Most providers have a command or a web console for this. Command-line shells use [`psql`](https://www.postgresql.org/docs/current/app-psql.html), so you need it installed locally.
- **A connection string**, to use other tools: [Database Studio](#open-database-studio), `pg_dump`, or a database client like [DBeaver](https://dbeaver.io/) or [pgAdmin](https://www.pgadmin.org/). It looks like `postgresql://user:password@host:port/dbname`.

Find your provider below to see how to get each.

## Fly.io {#flyio}

This applies to databases created by `wasp deploy fly` and to other Fly Postgres apps. If you use Fly's Managed Postgres instead, see [Fly's Managed Postgres docs](https://fly.io/docs/mpg/).

`wasp deploy fly` names your database app `<app-name>-db`. Inside it, your app's database is usually named after your server app, with underscores instead of dashes. For example, for a server app named `my-wasp-app-server`, the database is `my_wasp_app_server`.

### SQL shell

```bash
fly postgres connect -a <db-app-name> -d <db-name>
```

If you're not sure about the database name, leave out `-d <db-name>` and run `\l` in the shell to list all databases. Type `\q` to exit.

### Connection string

Fly databases are only reachable from inside Fly's private network, so you need to open a tunnel to yours first.

1. Get the database password, and copy it:

   ```bash
   fly ssh console -C "printenv OPERATOR_PASSWORD" -a <db-app-name>
   ```

2. Open the tunnel, and keep this terminal open while you work:

   ```bash
   fly proxy 5432 -a <db-app-name>
   ```

   :::caution Port 5432 might be in use
   The tunnel needs port 5432 free on your computer, but your local development database also uses it. Stop any database you started with `wasp db start`. Its Docker container can keep running even after you close its terminal, so check `docker ps` too.

   Alternatively, tunnel through a different local port, for example `fly proxy 15432:5432 -a <db-app-name>`, and use that port in the connection string.
   :::

3. Use this connection string, with the password from step 1, and your database name:

   ```
   postgresql://postgres:<password>@localhost:5432/<db-name>
   ```

When you're done, stop the `fly proxy` command to close the tunnel.

## Railway {#railway}

This applies to databases created by `wasp deploy railway` and to other Railway Postgres services.

### SQL shell

From your project directory, linked to your Railway project, run:

```bash
railway connect
```

Then pick your database service. See the [Railway CLI reference](https://docs.railway.com/reference/cli-api#connect).

### Connection string

Open your database service in the Railway dashboard, go to its _Variables_ tab, and copy `DATABASE_PUBLIC_URL`. The `DATABASE_URL` variable only works from inside Railway's private network.

## Heroku {#heroku}

### SQL shell

```bash
heroku pg:psql -a <app-name>
```

See [Managing Heroku Postgres using the CLI](https://devcenter.heroku.com/articles/managing-heroku-postgres-using-cli).

### Connection string

```bash
heroku config:get DATABASE_URL -a <app-name>
```

## Render {#render}

### SQL shell

Open your database in the Render dashboard, click _Connect_, go to the _External_ tab, and copy the _PSQL Command_. See [Connect to Render Postgres](https://render.com/docs/postgresql-creating-connecting).

### Connection string

Copy the _External Database URL_ from the same place.

## Supabase {#supabase}

### SQL shell

Use the _SQL Editor_ in the Supabase dashboard.

### Connection string

Click _Connect_ at the top of your project's dashboard. Use the direct connection string, or the session-mode pooler one if your network doesn't support IPv6 (see [Supabase IPv4/IPv6 considerations](../../../deployment/database.md#supabase-ipv4ipv6-considerations)). See [Connect to your database](https://supabase.com/docs/guides/database/connecting-to-postgres).

## Neon {#neon}

### SQL shell

Use the _SQL Editor_ in the Neon console.

### Connection string

Click _Connect_ on your project's dashboard, and turn off _Connection pooling_ to get the direct connection string. See [Connect from any application](https://neon.com/docs/connect/connect-from-any-app).

## Other providers {#other-providers}

Use the same connection string your server uses as `DATABASE_URL`. If your provider gives you both a pooled and a direct connection string, use the direct one. To open a SQL shell with it, run:

```bash
psql "<connection-string>"
```

If your database is only reachable from your server's private network, you'll need a tunnel. Check your provider's docs for how to open one, like in the [Fly.io](#flyio) instructions above.

## Run SQL statements

Wasp creates a table for each entity, named exactly like the entity. PostgreSQL lowercases names that aren't quoted, so put table and column names in double quotes:

```sql
SELECT "id", "expiresAt" FROM "Session" LIMIT 10;
```

## Open Database Studio {#open-database-studio}

To browse and edit your data in a web interface instead, run [`wasp db studio`](../../../advanced/cli.md) from your project directory, with `DATABASE_URL` set to your production connection string. Set it in your terminal for that one command:

```bash
DATABASE_URL="<connection-string>" wasp db studio
```

:::caution Don't put the production URL in `.env.server`
Setting `DATABASE_URL` in `.env.server` also works, but then you might forget to remove it, and run `wasp start` or `wasp db migrate-dev` against your production database.
:::

Database Studio only shows the tables in your Prisma schema. To see other tables, such as `_prisma_migrations`, use a SQL shell or a database client.

## Change data safely {#change-data-safely}

Before you change production data:

1. **Back up your database.** Use your provider's snapshot or backup feature, or dump it with [`pg_dump`](https://www.postgresql.org/docs/current/app-pgdump.html):

   ```bash
   pg_dump "<connection-string>" --format=custom --file=backup.dump
   ```

   The backup holds all your users' data, including password hashes, so store it somewhere safe and delete it when you no longer need it.

2. **Run your changes in a transaction.** In `psql`, start with `BEGIN;`, then run your statements. Each one prints how many rows it changed. If the numbers look right, run `COMMIT;` to save the changes. Otherwise, run `ROLLBACK;` to undo them.

   ```sql
   BEGIN;
   DELETE FROM "Session" WHERE "userId" = '<auth-id>';
   -- psql prints: DELETE 3
   COMMIT;
   ```

3. **Run a `SELECT` with the same `WHERE` first**, to see which rows a `DELETE` or `UPDATE` will touch.

If you only need to look at data, consider creating a read-only database user for it, so you can't change anything by accident.

When you're done, close any tunnels you opened, and never commit connection strings to version control.
