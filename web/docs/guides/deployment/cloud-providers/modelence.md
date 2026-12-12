---
title: "Modelence: deploy a Wasp app from your coding agent"
sidebar_label: Modelence
description: "Deploy a Wasp app to Modelence, which builds it from source: define the server, client and database in modelence.config.json, then deploy from Claude Code, Cursor or Codex."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import AddExternalAuthEnvVarsReminder from './_addExternalAuthEnvVarsReminder.md'
import { SecretGeneratorBlock } from '@site/src/components/SecretGeneratorBlock'
import { Server, Client, Database } from '../DeploymentTag'

# Modelence

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.27", Modelence: new Date("2026-12-11") }} />

## Deploy Wasp on Modelence <Server /> <Client /> <Database />

This guide shows you how to deploy the server, client, and provision a database on [Modelence](https://modelence.com/), a managed cloud that runs on AWS.

Modelence builds your Wasp app from source, so you don't need to run `wasp build` locally before deploying. The server and the client run as one service: the server handles the API, and the same service serves the client's static files, so both live on one URL. You define the setup in a `modelence.config.json` file, and a coding agent (Claude Code, Cursor or Codex) runs the deploy.

For more details, such as testing the production build locally and a checklist before launch, see the [Wasp guide on the Modelence site](https://modelence.com/deploy/wasp).

### Prerequisites

To get started, follow these steps:

1. Make sure your app uses PostgreSQL. SQLite only works in development, see [Databases](../../../features/data/databases.md).
1. Generate your initial database migrations locally by running `wasp db migrate-dev` and commit the `migrations/` directory. The server applies them when it starts. If you created migrations while the app was on SQLite, delete the `migrations/` directory and generate them again for PostgreSQL.
1. If your app sends emails, set `emailSender` to a production provider. The build fails with the [`Dummy` provider](../../../features/email.md#dummy).

### Create modelence.config.json

Create a `modelence.config.json` file in the root of your project. It defines one service that runs the server and serves the client, and a PostgreSQL database:

```json title="modelence.config.json"
{
  "$schema": "https://cloud.modelence.com/schema/modelence.config.json?version=2",
  "resources": {
    "web": {
      "type": "service",
      "image": "node-26-slim",
      "build": {
        "commands": [
          "npm install -g @wasp/cli@<wasp-version>",
          "wasp install",
          "wasp build",
          "npx vite build",
          "cp .wasp/out/web-app/build/200.html .wasp/out/web-app/build/index.html",
          "cd .wasp/out/server && npm install && npx prisma generate --schema=../db/schema.prisma && npm run bundle"
        ]
      },
      "start": {
        "commands": [
          "cd .wasp/out/server",
          "WASP_WEB_CLIENT_URL=$SITE_URL WASP_SERVER_URL=$SITE_URL npm run start-production"
        ]
      },
      "static": [{ "path": "/", "dir": ".wasp/out/web-app/build" }],
      "healthCheck": { "type": "http", "path": "/up" }
    },
    "main-db": { "type": "postgres" }
  },
  "env": {
    "DATABASE_URL": { "type": "resource", "resource": "main-db", "output": "url" },
    "REACT_APP_API_URL": { "type": "text", "scopes": ["build"] },
    "JWT_SECRET": { "type": "secret" }
  }
}
```

Replace `<wasp-version>` with the exact Wasp version you use locally (run `wasp version`). It must satisfy the `wasp.version` range in your `main.wasp.ts`.

Here's what the file does:

- The build installs the Wasp CLI and your app's packages, builds the server and the client, and copies `200.html` to `index.html`, so the client's routes (such as `/login`) load the app.
- At start, `start-production` applies your migrations and then starts the server. Modelence sets `SITE_URL` to the environment's URL, and since the server and the client share it, it's used for both `WASP_SERVER_URL` and `WASP_WEB_CLIENT_URL`.
- `static` serves the client's files at `/` and passes every other request (such as `/auth/*`, `/operations/*` and WebSockets) to the server.
- `main-db` creates the PostgreSQL database and gives the server its URL as `DATABASE_URL`.
- `JWT_SECRET` is a secret, so you enter its value during the deploy and it never goes into your repository. Add your email provider's variables (such as `SENDGRID_API_KEY`) the same way, with `"type": "secret"`.

Commit the file and the `migrations/` directory.

### Deploy the app

1. Open your project in your coding agent and tell it:

    ```
    Deploy using modelence.com/skill.md
    ```

    The agent checks `modelence.config.json` and starts the deploy. It gives you a link to sign up or sign in and choose the app and environment, and the first deploy asks which region to use.

2. When the agent asks for environment variables, use these values:

    | Variable | Value |
    |---|---|
    | `REACT_APP_API_URL` | The environment's URL, `https://<app>-<environment>.cloud.modelence.app` |
    | `JWT_SECRET` | A random string at least 32 characters long<br /><SecretGeneratorBlock /> |

    <AddExternalAuthEnvVarsReminder />

Modelence creates the database, builds the service and serves your app at the environment's URL.

:::caution
`REACT_APP_API_URL` must be set **before** the client build runs. Vite embeds it into the compiled JavaScript at build time, so if you change it later (for example, when you add a custom domain), deploy again to rebuild the client.
:::

### Custom domain

Add your domain in the Modelence dashboard under **Domains** and make it the primary domain. Then set `REACT_APP_API_URL` to it under **Environment variables** and deploy again. `WASP_SERVER_URL` and `WASP_WEB_CLIENT_URL` follow the primary domain on their own.

### Redeploying after changes

Ask your coding agent to deploy again. If you changed your entities, run `wasp db migrate-dev` locally first and commit the new migration files. The server runs `prisma migrate deploy` on startup, so new migrations are applied automatically on each deploy.
