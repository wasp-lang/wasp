---
title: "Cloud providers: deploy Wasp by guide or by hand"
sidebar_label: Cloud providers
description: Deploy Wasp to any provider that runs Docker images and hosts PostgreSQL. Follow a guide for Fly.io, Railway and others, or deploy by hand.
---

import { CardLink } from '@site/src/components/CardLink'

# Cloud providers

You can deploy the built Wasp app wherever and however you want, as long as your provider/server supports running a Docker image (or a Node.js server) and a PostgreSQL database.

The client and the server run together, as one app on one address. Wasp doesn't support hosting them separately, so you can't put the client on a static host.

## Guides

We have step-by-step guides for deploying your Wasp app to some of the most popular providers:

<CardLink to="../../guides/deployment/cloud-providers/vercel" kind="guide" title="Deploying Wasp to Vercel" description="Uses Vercel Functions, Vercel CLI, Supabase integration" />

<CardLink to="../../guides/deployment/cloud-providers/cloudflare" kind="guide" title="Wasp on Cloudflare Workers" description="Not supported yet: why, and how to use Cloudflare as a CDN" />

<CardLink to="../../guides/deployment/cloud-providers/flyio" kind="guide" title="Deploying Wasp to Fly.io" description="Uses Fly.io, fly CLI, Docker" />

<CardLink to="../../guides/deployment/cloud-providers/heroku" kind="guide" title="Deploying Wasp to Heroku" description="Uses Heroku, heroku CLI, Docker" />

<CardLink to="../../guides/deployment/cloud-providers/netlify" kind="guide" title="Wasp on Netlify" description="Not supported yet: why, and where to deploy instead" />

<CardLink to="../../guides/deployment/cloud-providers/railway" kind="guide" title="Deploying Wasp to Railway" description="Uses Railway, Railway CLI" />

<CardLink to="../../guides/deployment/cloud-providers/render" kind="guide" title="Deploying Wasp on Render" description="Uses Render, Blueprint (IaC)" />

If your desired provider isn't on the list, no worries, you can still deploy your app - it just means we don't yet have a step-by-step guide for you to follow.
Check the community guides in [awesome-wasp](https://github.com/wasp-lang/awesome-wasp), and feel free to add one there if you'd like to write it yourself :)

## Manual deployment

Deploying a Wasp app comes down to the following:

1. Generating deployable code.
2. Deploying a PostgreSQL database and keeping it running.
3. Building and deploying your app's Docker image.

Let's go through each of these steps.

### 1. Generating Deployable Code

Running the command `wasp build` generates deployable code for the whole app in the `.wasp/out/` directory.

```
wasp build
```

:::caution PostgreSQL in production
You won't be able to build the app if you are using SQLite as a database (which is the default database).
You'll have to [switch to PostgreSQL](../../features/data/databases.md#migrating-from-sqlite-to-postgresql) before deploying to production.
:::

### 2. Deploying the Database

Any PostgreSQL database will do, as long as you provide your app with the correct `DATABASE_URL` env var and ensure that the database is accessible from it. If your database provider gives you a pooled and a direct connection string, read [Connection poolers](../database.md#connection-poolers) to choose which one to use.

### 3. Building and Deploying the App

There's a `Dockerfile` in the `.wasp/out` directory that builds an image with your whole app, both the client and the server. When the image starts, it applies the pending database migrations and runs your app.

Build it with your [client env vars](../env-vars.md#client-env-vars), if you have any:

```shell
docker build .wasp/out --tag myapp --build-arg WASP_CLIENT_ENV="$(cat .env.client.production)"
```

Then, deploy the image to a hosting provider and set the [required server env vars](../env-vars.md#server-env-vars). Usually, you use the provider's dashboard UI or a CLI tool for that. Many providers can also build the image for you from the `.wasp/out` directory.

Set the port your provider expects in the `PORT` env var. If the provider doesn't tell you which one to use, pick one, like `8080`, and tell the provider about it.

#### Without Docker

If your provider runs Node.js apps directly, build the app from your project's root and start it from there:

```shell
wasp install
wasp build
npx vite build
node .wasp/out/server/startProduction.mts
```

Set your client env vars when you run `npx vite build`, and the server ones when you start the app. The last command also applies the pending database migrations.

### 4. Setting Up Your Hosting Provider

Your provider might have these settings too. They keep your app running while you deploy a new version.

#### Health check {#health-check}

Set the path of the health check to `/up`. It answers with a `200` status once your app is running. If you use [`client.baseDir`](../../advanced/client-customization/client-config.md#base-directory), add it to the start of the path.

#### Time to stop {#time-to-stop}

Give your app 30 seconds to stop before the provider kills it. Your app uses that time to finish the requests and [Jobs](../../features/jobs.md) in progress, and waits for them up to 25 seconds. If your provider gives it less time, set the `SERVER_SHUTDOWN_TIMEOUT` env var to a lower number of seconds. Providers might call this a grace period, a stop or kill timeout, or a draining time.

#### WebSockets

If you use [WebSockets](../../features/websockets.md) and your provider has a setting for them, turn it on.
