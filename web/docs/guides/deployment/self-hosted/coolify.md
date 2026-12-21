---
title: "Coolify: deploy a Wasp app to your own server"
sidebar_label: Coolify
description: "Deploy a Wasp app to Coolify on your own server: create the database and app resources, and build a Docker image with a GitHub Action."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import { SecretGeneratorBlock } from "@site/src/components/SecretGeneratorBlock";

# Coolify

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.24", Coolify: "4.0.0-beta.462" }} />

## Deploy Wasp with Coolify

This guide shows you how to deploy a Wasp application to [Coolify](https://coolify.io/), a self-hosted deployment platform that makes managing your infrastructure easy.

### Prerequisites

- A server with [Coolify installed](https://coolify.io/self-hosted)
- A domain name
- A GitHub repository with your Wasp application

### Overview

Deploying to Coolify involves:

1. Creating your app and its database in Coolify
2. Building a Docker image using GitHub Actions
3. Triggering Coolify to pull and deploy the image

### Step 1: Set Up Your Domain

Point your DNS A record to your server IP:

- `@` (root) → server IP (for `myapp.com`)

### Step 2: Create Coolify Resources

#### Create the Database

1. Create a new resource and select **PostgreSQL**
2. Use the default PostgreSQL variant
3. Name it `myapp-db`
4. Click **Start** to set up the database
5. Copy the **Postgres URL (internal)** - you'll need this later

#### Create the App

1. Create a new resource and select **Docker Image**
2. Set the image name to `ghcr.io/<your-github-username>/myapp`
3. Name it `myapp`
4. Configure:
   - **Domains**: `https://<your-domain>`
   - **Docker Image Tag**: `main`
   - **Port Exposes**: `3000`
5. Click **Save**
6. Go to **Healthcheck**, set the path to `/api/up` and the port to `3000`, and enable it. Coolify then keeps the old version of your app running until the new one works.

### Step 3: Configure Server Environment Variables

In your app, go to **Environment Variables** and add:

| Variable              | Value                                               |
| --------------------- | --------------------------------------------------- |
| `DATABASE_URL`        | The Postgres URL (internal) from step 2             |
| `JWT_SECRET`          | Random string at least 32 characters long: <SecretGeneratorBlock />    |
| `PORT`                | `3000`                                              |
| `WASP_WEB_CLIENT_URL` | `https://<your-domain>`                             |
| `WASP_SERVER_URL`     | `https://<your-domain>`                             |

Add any other environment variables your app needs (from `.env.server`).

### Step 4: Create GitHub Action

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

      - name: Trigger Deploy Webhook
        run: |
          curl --fail "$COOLIFY_WEBHOOK" --header "Authorization: Bearer $COOLIFY_TOKEN"
        env:
          COOLIFY_WEBHOOK: ${{ secrets.COOLIFY_WEBHOOK }}
          COOLIFY_TOKEN: ${{ secrets.COOLIFY_TOKEN }}
```

### Step 5: Configure GitHub Secrets

In your GitHub repository, go to **Settings > Secrets and variables > Actions** and add:

#### `COOLIFY_WEBHOOK`

1. Go to your app in Coolify
2. Click **Webhooks**
3. Copy the **Deploy Webhook** URL

#### `COOLIFY_TOKEN`

1. In Coolify, go to **Settings** and under **Advanced** enable API Access
2. Go to **Keys & Tokens** > **API tokens**
3. Create a new API token with **Deploy** permissions
4. Copy the token

### Step 6: Deploy

Push to the `main` branch and the GitHub Action will:

1. Build your Wasp application
2. Create a Docker image with your whole app
3. Push the image to GitHub Container Registry
4. Trigger Coolify to deploy the new image
