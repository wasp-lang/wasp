---
title: "Vercel: deploy a Wasp app and database"
sidebar_label: Vercel
description: "Deploy a Wasp app to Vercel as a Vercel Function, with a Supabase database from the Vercel Marketplace. Jobs and WebSockets are not supported."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import AddExternalAuthEnvVarsReminder from './_addExternalAuthEnvVarsReminder.md'
import { SecretGeneratorBlock } from '@site/src/components/SecretGeneratorBlock'

# Vercel

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.27", Vercel: new Date("2026-09-07") }} />

## Deploy Wasp to Vercel

This guide shows you how to deploy your Wasp app to [Vercel](https://vercel.com/), and provision a PostgreSQL database for it from the [Vercel Marketplace](https://vercel.com/marketplace). You will need a Vercel account to follow these instructions.

### Overview

Your app becomes a single Vercel project:

- Vercel serves your app's static files from its CDN.
- Everything else, like your pages, Operations, APIs and auth, runs in a [Vercel Function](https://vercel.com/docs/functions).
- The database is a PostgreSQL database from the Vercel Marketplace (we use [Supabase](https://supabase.com/) in this guide). Vercel gives your project its connection details as env vars.

Vercel builds your app on its servers, so the native packages your app uses match the machines that run it.

Throughout this guide, we use `my-wasp-app` as the name of the Vercel project, but you can pick any name you like. Vercel gives it a production domain of the form `https://my-wasp-app.vercel.app` (you can change it to a custom domain in your project's **Settings → Domains** tab).

### Limitations

Vercel Functions are serverless: they start when a request comes in and stop soon after. This works well for most apps, but it comes with some constraints:

- [Jobs](../../../features/jobs.md) are not supported, since nothing runs between requests.
- [WebSockets](../../../features/websockets.md) are not supported.
- Global state (e.g. singletons or top-level variables) is reset when a function stops, so only use it for caching, not for important data or app logic.
- Every time a function starts, it runs your [server `setupFn`](../../../advanced/server-customization/server-config.md#setup-function) before it answers. Keep it quick.

:::caution
Wasp can't detect where you deploy your app, so it can't warn you if your app relies on any of the above features. Please double-check before deploying to Vercel.
:::

If your app relies on any of these, deploy it to a provider that keeps your app running, like the ones in the [other guides](../../../deployment/methods/cloud-providers.md).

### Pricing

We estimate that Vercel's free plan is sufficient as a testing ground for most apps, or as production deployment for small-scale, non-commercial apps. For a large-scale app or a commercial one, you may need to consider a paid plan to handle increased traffic.

Please check Vercel's [pricing page](https://vercel.com/pricing#:~:text=Vercel%20Functions) for the most up-to-date information on their plans and their allowances, as well as their [Fair Usage guidelines](https://vercel.com/docs/limits/fair-use-guidelines#commercial-usage) on what constitutes commercial use.

### Prerequisites

To get started, follow these steps:

1. In your Wasp project directory, run `wasp install` to install dependencies, then run `wasp build`.
1. Create a [Vercel](https://vercel.com/signup) account.
1. Log in with the Vercel CLI by running `npx vercel login`. A browser tab will open to authenticate you.
1. In your Wasp project directory, run `npx vercel link`. Follow the prompts to link your project to a new Vercel project (e.g. `my-wasp-app`), and use the default settings otherwise.

### Setting up the database

We'll use [Supabase](https://supabase.com/) from the Vercel Marketplace. From your project directory, run:

```shell
npx vercel integration add supabase
```

The first time, the CLI will ask you to accept the Marketplace terms in your browser. Open the link it prints, accept the terms and run the command again. Vercel creates a Supabase database, connects it to your project and adds a set of `POSTGRES_*` and `SUPABASE_*` env vars to it.

Wasp expects the connection string in the `DATABASE_URL` env var, so we need to copy it over. Use the value of `POSTGRES_PRISMA_URL`: this is Supabase's transaction-mode pooler, which is the one [recommended for serverless](https://supabase.com/docs/guides/database/connecting-to-postgres#pooler-transaction-mode). You can use the CLI to copy the value from one env var to the other:

```shell
npx vercel env run -- printenv POSTGRES_PRISMA_URL
# Copy the line that starts with "postgres://"

npx vercel env add --no-sensitive DATABASE_URL production
# Paste it when prompted
```

Prisma migrations can't run through the transaction-mode pooler, so the build script in the next section runs them with `POSTGRES_URL_NON_POOLING` (Supabase's session-mode pooler) instead. Read the [Connection poolers guide](../database/connection-poolers.md) to learn more about this setup.

You can also use the Supabase dashboard to manage your database, run queries, and view logs. You can access it from the **Storage** tab of your Vercel project: click the database, then the **Open in Supabase** button.

:::warning
The Supabase database is linked to your Vercel account. If you remove the integration or delete your Vercel account, the database will be deleted along with it. If you're moving out of Vercel but want to keep your data in Supabase, [transfer the project](https://supabase.com/docs/guides/platform/project-transfer) to a standalone Supabase organization first.
:::

### Deploying the app

1. Create a `vercel-build.sh` script in your project directory. Vercel runs it to build your app:

   ```shell title="vercel-build.sh"
   set -e

   SCHEMA=.wasp/out/db/schema.prisma

   npx prisma generate --schema=$SCHEMA
   DATABASE_URL=$POSTGRES_URL_NON_POOLING npx prisma migrate deploy --schema=$SCHEMA

   NITRO_PRESET=vercel npx vite build

   # Vercel looks for the built app in the project's `.vercel/output` directory.
   rm -rf .vercel/output
   mkdir -p .vercel
   cp -r .wasp/out/server/.vercel/output .vercel/output
   ```

   The script generates the Prisma client, applies the pending database migrations (with the session-mode pooler, as explained above), and builds your app in the format that Vercel expects.

1. Create a `vercel.json` in your project directory that tells Vercel how to build your app:

   ```json title="vercel.json"
   {
     "$schema": "https://openapi.vercel.sh/vercel.json",
     "framework": null,
     "installCommand": "npm install",
     "buildCommand": "sh vercel-build.sh"
   }
   ```

1. Create a `.vercelignore` that keeps local files (and, importantly, your `.env` files) out of the upload:

   ```gitignore title=".vercelignore"
   node_modules
   .vercel
   .env*
   .wasp/out/build
   .wasp/out/server/.vercel
   ```

1. Add the remaining [required server env vars](../../../advanced/env-vars.md#server-general-configuration) to the production environment, one at a time, with `npx vercel env add <NAME> production`:
   - `PORT` set to `3000`. Vercel doesn't use it, but Wasp requires it.
   - `WASP_WEB_CLIENT_URL` set to your app's domain (e.g. `https://my-wasp-app.vercel.app`). The `https://` prefix is required!
   - `JWT_SECRET` set to a random string at least 32 characters long<br /><SecretGeneratorBlock />

   If you use [client env vars](../../../deployment/env-vars.md#client-env-vars), add them the same way. Vercel passes them to the build.

   <AddExternalAuthEnvVarsReminder />

1. Deploy your app from your project directory:

   ```shell
   npx vercel deploy --prod
   ```

   Vercel uploads the project, runs the build script (including the database migrations) and deploys your app. Once it finishes, your app is live at `https://my-wasp-app.vercel.app`.

### Updates and redeploying

When you make updates and need to redeploy:

1. Run `wasp build` to rebuild your app.
1. Deploy it from your project directory:

   ```shell
   npx vercel deploy --prod
   ```
