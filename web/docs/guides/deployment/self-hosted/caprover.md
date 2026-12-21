---
title: "CapRover: deploy a Wasp app to your own server"
sidebar_label: CapRover
description: "Deploy a Wasp app to CapRover, a self-hosted PaaS: create the app and its PostgreSQL database, then build and deploy a Docker image with GitHub Actions."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import { SecretGeneratorBlock } from "@site/src/components/SecretGeneratorBlock";

# CapRover

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.24", Caprover: "1.14.1" }} />

## Deploy Wasp with Caprover

This guide shows you how to deploy a Wasp application to [Caprover](https://caprover.com/), a self-hosted PaaS (Platform as a Service) for managing your deployments.

### Prerequisites

- A server with [Caprover installed](https://caprover.com/docs/get-started.html#prerequisites)
- A domain name
- A GitHub repository with your Wasp application

### Overview

Deploying to Caprover involves:

1. Creating your app and its database in Caprover
2. Building a Docker image using GitHub Actions
3. Triggering Caprover to deploy the image

### Step 1: Set Up Your Domain

Point your DNS A record to your server IP:

- `@` (root) → server IP (for `myapp.com`)

:::tip
If you followed Caprover's install instructions with `*.apps` subdomain setup, you can use `https://myapp.apps.mydomain.com` for quick testing.
:::

### Step 2: Create Caprover Apps

#### Create the Database

1. Go to **One-Click Apps** and select **PostgreSQL**
2. Name it `myapp-db`
3. Set version to `18` (or whichever version is latest)
4. Deploy it
5. Note the connection string: `postgresql://postgres:<password>@srv-captain--myapp-db:5432/postgres`

#### Create the App

1. Create a new app named `myapp`
2. Go to **HTTP Settings**:
   - Connect domain `https://<your-domain>`
   - Click **Enable HTTPS**
   - Set **Container HTTP Port** to `3000`
   - Enable **Force HTTPS** and **Websocket Support**
3. Go to **App Configs** and add this to **Service Update Override**. It gives your app 30 seconds (in nanoseconds) to finish the requests and [Jobs](../../../features/jobs.md) in progress when it stops:

   ```yaml
   TaskTemplate:
     ContainerSpec:
       StopGracePeriod: 30000000000
   ```

4. Click **Save & Restart**

### Step 3: Configure Server Environment Variables

In your app, go to **App Configs > Environment Variables** and add:

| Variable              | Value                                                                  |
| --------------------- | ---------------------------------------------------------------------- |
| `DATABASE_URL`        | `postgresql://postgres:<password>@srv-captain--myapp-db:5432/postgres` |
| `JWT_SECRET`          | Random string at least 32 characters long: <SecretGeneratorBlock />    |
| `PORT`                | `3000`                                                                 |
| `WASP_WEB_CLIENT_URL` | `https://<your-domain>`                                                |
| `WASP_SERVER_URL`     | `https://<your-domain>`                                                |

Add any other environment variables your app needs (from `.env.server`).

### Step 4: Enable GitHub Container Registry Access

1. In Caprover, go to **Cluster**
2. Add a new **Remote Registry**:
   - **Username**: Your GitHub username
   - **Password**: Your GitHub personal access token
   - **Domain**: `ghcr.io`
   - **Image Prefix**: Your GitHub username

### Step 5: Create GitHub Action

Create `.github/workflows/deploy.yml` in your repository:

```yaml title=".github/workflows/deploy.yml"
name: "Deploy"

on:
  push:
    branches:
      - "main"

concurrency:
  group: deployment
  cancel-in-progress: true

env:
  WASP_VERSION: "{pinnedLatestWaspVersion}"
  CAPROVER_APP_NAME: "myapp"
  # The image name has to be all lowercase.
  DOCKER_IMAGE: "ghcr.io/<your-github-username>/myapp:main"

jobs:
  build-and-push-images:
    permissions:
      contents: read
      packages: write
    runs-on: ubuntu-latest
    # Remove this block if your app is NOT in an 'app' folder
    defaults:
      run:
        working-directory: ./app
    steps:
      - name: Checkout repository
        uses: actions/checkout@v4

      - name: Log in to Container registry
        uses: docker/login-action@v3
        with:
          registry: ghcr.io
          username: ${{ github.repository_owner }}
          password: ${{ secrets.GITHUB_TOKEN }}

      - name: Setup Node.js
        uses: actions/setup-node@v6
        with:
          node-version: "{minimumNodeJsVersion}"

      - name: Install Wasp
        shell: bash
        run: npm i -g @wasp/cli@${{ env.WASP_VERSION }}

      - name: Install Wasp app dependencies
        run: wasp install

      - name: Build Wasp app
        run: wasp build

      - name: Build Docker image
        run: docker build .wasp/out --tag "$DOCKER_IMAGE" --build-arg WASP_CLIENT_ENV
        env:
          # Your client env vars, one per line. Remove it if you don't have any.
          WASP_CLIENT_ENV: |
            REACT_APP_SOME_VAR_NAME=somevalue

      - name: Push Docker image
        run: docker push "$DOCKER_IMAGE"

      - name: Deploy to Caprover
        uses: caprover/deploy-from-github@v1.1.2
        with:
          server: ${{ secrets.CAPROVER_SERVER }}
          app: ${{ env.CAPROVER_APP_NAME }}
          token: ${{ secrets.CAPROVER_APP_TOKEN }}
          image: ${{ env.DOCKER_IMAGE }}
```

### Step 6: Configure GitHub Secrets

In your GitHub repository, go to **Settings > Secrets and variables > Actions** and add:

#### `CAPROVER_SERVER`

Your Caprover dashboard URL, e.g., `https://captain.apps.mydomain.com`

#### `CAPROVER_APP_TOKEN`

1. Go to your app in Caprover
2. Under **Deployment**, find **Method 1: Official CLI**
3. Click **Enable App Token**
4. Copy the token

### Step 7: Deploy

Push to the `main` branch and the GitHub Action will:

1. Build your Wasp application
2. Create a Docker image with your whole app
3. Push the image to GitHub Container Registry
4. Deploy the app to Caprover

When the deployment finishes, `https://<your-domain>/api/up` answers with a `200` status.
