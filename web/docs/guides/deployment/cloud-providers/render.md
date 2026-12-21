---
title: "Render: deploy a Wasp app with a Blueprint"
sidebar_label: Render
description: "Deploy a Wasp app to Render, which builds it from source: define your app and its database in a render.yaml Blueprint, then push to redeploy."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import AddExternalAuthEnvVarsReminder from './_addExternalAuthEnvVarsReminder.md'

# Render

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.24", Render: new Date("2026-04-15") }} />

## Deploy Wasp on Render

This guide shows you how to deploy your Wasp app and provision a database for it on Render.

Unlike the other providers listed here, Render builds your Wasp app from source on its servers, so you don't need to run `wasp build` locally before deploying. You'll define your entire deployment setup in a `render.yaml` file that Render uses as a [Blueprint](https://docs.render.com/infrastructure-as-code) to create and configure all services.

### Prerequisites

To get started, follow these steps:

1. Create a [Render](https://render.com/) account.
1. Push your Wasp project to a Git repository (GitHub, GitLab, or Bitbucket).
1. Generate your initial database migrations locally by running `wasp db migrate-dev` and commit the `migrations/` directory. Render needs these migration files in the repo to set up your database.

### Create the render.yaml Blueprint

Create a `render.yaml` file in the root of your repository. This defines your app and its database:

```yaml title="render.yaml"
services:
  # Your app -- Render installs Wasp and builds from source
  - type: web
    name: <app-name>
    runtime: node
    plan: <plan>
    region: <region>
    branch: main
    buildCommand: >-
      npm install -g @wasp/cli@<wasp-version> &&
      export PATH="$(npm prefix -g)/bin:$PATH" &&
      wasp install &&
      wasp build &&
      npx vite build
    startCommand: node .wasp/out/server/startProduction.mts
    healthCheckPath: /api/up
    envVars:
      - key: DATABASE_URL
        fromDatabase:
          name: <app-name>-db
          property: connectionString
      - key: JWT_SECRET
        generateValue: true
      - key: WASP_WEB_CLIENT_URL
        sync: false # you'll fill this in after the first deploy
      - key: WASP_SERVER_URL
        sync: false # you'll fill this in after the first deploy
      - key: NODE_VERSION
        value: "26"

databases:
  - name: <app-name>-db
    plan: <plan>
    region: <region>
    postgresMajorVersion: "18"
```

You should replace the following values for your app:

| Variable | Value | Example |
|---|---|---|
| `<app-name>` | A unique name for your app | `my-wasp-app` |
| `<wasp-version>` | The Wasp CLI version you're using | `0.27` |
| `<plan>` | The Render plan for your services | `free` |
| `<region>` | The Render region closest to your users | `oregon` |

:::caution
The Render free-tier PostgreSQL database [expires after 30 days](https://render.com/docs/free#30-day-limit). Use the Starter plan or an external provider for production.
:::

Commit this file and push to your repository:

```bash
git add render.yaml
git commit -m "Add Render Blueprint"
git push origin main
```

### Deploy with the Blueprint

1. In the Render Dashboard, click **New > Blueprint**.
2. Connect your Git repository and select the branch with the `render.yaml`.
3. Render will parse the Blueprint and show the resources it will create. Do not fill out the environment variables form yet. Click **Apply**.

This will try to create your app and its database. It will fail initially, as some environment variables are missing.

#### Set the Environment Variables

Wait until your app is created. Go to it in the Render Dashboard and note its URL (usually `https://<app-name>.onrender.com`).

Go to **Settings > Environment** and set the following variables. When you're done, click **Save and rebuild**:

| Variable | Value |
|---|---|
| `WASP_WEB_CLIENT_URL` | `https://<app-name>.onrender.com` |
| `WASP_SERVER_URL` | `https://<app-name>.onrender.com` |

If you use [client env vars](../../../deployment/env-vars.md#client-env-vars), like `REACT_APP_SOME_VAR_NAME`, add each of them here too. They have to be set **before** the build runs, because it embeds their values into the client's files.

<AddExternalAuthEnvVarsReminder />

### Redeploying After Changes

Render auto-deploys when it detects a new commit on the configured branch. Just push your changes:

```bash
git push origin main
```

If you have new database model changes, make sure to run `wasp db migrate-dev` locally first and commit the generated migration files along with your code changes. Your app runs `prisma migrate deploy` on startup, so new migrations are applied automatically on each deploy.

:::note Build time
Render installs Wasp and compiles the app from source on each deploy. On the free tier, this can take 10-15 minutes. If builds consistently time out, consider upgrading to the Starter plan.
:::
