---
title: "Railway: deploy a Wasp app manually with the CLI"
sidebar_label: Railway
description: "Deploy a Wasp app to Railway by hand with the Railway CLI: create a project with PostgreSQL, set the env vars, deploy your app, and redeploy after changes."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import AddExternalAuthEnvVarsReminder from './_addExternalAuthEnvVarsReminder.md'
import { SecretGeneratorBlock } from '@site/src/components/SecretGeneratorBlock'

# Railway

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.24", Railway: new Date("2026-04-06") }} />

## Automatic Deployment

We recommend that you use [Wasp Deploy](../../../deployment/methods/wasp-deploy/railway.md) to deploy your Wasp app to Railway. Wasp CLI automates deploying your app and its database with one command.

## Manual Deployment

This guide shows you how to deploy your Wasp app and provision a database for it on Railway.

### Prerequisites

To get started, follow these steps:

1. In your Wasp project directory, run `wasp install` to install dependencies, then run `wasp build`.
1. Create a [Railway](https://railway.com/) account.
1. Install the [Railway CLI](https://docs.railway.com/develop/cli#installing-the-cli).
1. Run `railway login` and a browser tab will open to authenticate you.

### Create New Project

Let's create our Railway project:

1. Go to your [Railway dashboard](https://railway.com/dashboard), click on **New Project**, and select **Deploy PostgreSQL** from the dropdown menu.
1. Once the project is created, left-click on the **Create** button in the top right corner and select **Empty Service**.
1. Click on the new service, and change its name to `app`.
1. Deploy the changes by pressing the **Deploy** button on top.

### Deploy Your App to Railway

#### Set Up a Domain

1. Go to the `app` service's **Settings** tab, and click **Generate Domain**.
1. Enter `8080` as the port and click **Generate Domain**.
1. Copy the domain, as you will need it in the next step.

#### Set the Environment Variables

Go to the `app` service's **Variables** tab:

1. Click **Variable reference** and select `DATABASE_URL` (it will populate it with the correct value).

1. Add `PORT` with the value `8080`.

1. Add `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL`, both with the domain of your app (e.g. `https://app-production-XXXX.up.railway.app`). The `https://` prefix is required!

1. Add `JWT_SECRET` with a random string at least 32 characters long<br /><SecretGeneratorBlock />

1. Add `RAILWAY_DEPLOYMENT_DRAINING_SECONDS` with the value `30`. It gives your app time to finish the requests and [Jobs](../../../features/jobs.md) in progress when you deploy a new version.

1. If you use [client env vars](../../../deployment/env-vars.md#client-env-vars), add `WASP_CLIENT_ENV` with one client env var per line, like in a `.env` file. Railway passes it to the build of your app.

<AddExternalAuthEnvVarsReminder />

#### Set Up a Health Check

In the `app` service's **Settings** tab, add an HTTP healthcheck with the path `/api/up`. Railway then keeps the old version of your app running until the new one works.

#### Deploying the App

1. Move into the `.wasp/out` directory:

    ```shell
    cd .wasp/out
    ```

2. Link the `.wasp/out` directory to your newly created Railway project:

    ```shell
    railway link
    ```

    Select `app` when prompted to select a service.

3. Push and deploy the project:

    ```shell
    railway up --ci
    ```

    <small>

    We use the `--ci` flag to limit the log output to only the build process.
    </small>

    Railway will locate the `Dockerfile` in `.wasp/out` and deploy your app.

And now your Wasp app should be deployed!

Back in your [Railway dashboard](https://railway.com/dashboard), click on your project and you should see your newly deployed services: PostgreSQL and your app.

### Updates & Redeploying

When you make updates and need to redeploy:

1. Run `wasp build` to rebuild your app.
1. Go into the `.wasp/out` directory and deploy it:

    ```shell
    cd .wasp/out
    railway up --ci
    ```
