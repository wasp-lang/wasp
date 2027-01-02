---
title: "Cloud providers: deploy Wasp by guide or by hand"
sidebar_label: Cloud providers
description: Deploy Wasp to any provider that runs Node.js, serves static files and hosts PostgreSQL. Follow a guide for Vercel, Fly.io and others, or deploy by hand.
---

import BuildingTheWebClient from './_building-the-web-client.md'
import { CardLink } from '@site/src/components/CardLink'

# Cloud providers

You can deploy the built Wasp app wherever and however you want, as long as your provider/server supports running a Node.js server, serving static files, and running a PostgreSQL database.

## Guides

We have step-by-step guides for deploying your Wasp app to some of the most popular providers:

<CardLink to="../../guides/deployment/cloud-providers/vercel" kind="guide" title="Deploying Wasp to Vercel" description="Uses Vercel, Vercel CLI, Supabase integration" />

<CardLink to="../../guides/deployment/cloud-providers/cloudflare" kind="guide" title="Deploying Wasp to Cloudflare Workers" description="Uses Cloudflare Workers, Wrangler CLI" />

<CardLink to="../../guides/deployment/cloud-providers/flyio" kind="guide" title="Deploying Wasp to Fly.io" description="Uses Fly.io, fly CLI, Docker" />

<CardLink to="../../guides/deployment/cloud-providers/heroku" kind="guide" title="Deploying Wasp to Heroku" description="Uses Heroku, heroku CLI, Docker" />

<CardLink to="../../guides/deployment/cloud-providers/netlify" kind="guide" title="Deploying Wasp to Netlify" description="Uses Netlify, Netlify CLI" />

<CardLink to="../../guides/deployment/cloud-providers/railway" kind="guide" title="Deploying Wasp to Railway" description="Uses Railway, Railway CLI" />

<CardLink to="../../guides/deployment/cloud-providers/render" kind="guide" title="Deploying Wasp on Render" description="Uses Render, Blueprint (IaC)" />

If your desired provider isn't on the list, no worries, you can still deploy your app - it just means we don't yet have a step-by-step guide for you to follow.
Check the community guides in [awesome-wasp](https://github.com/wasp-lang/awesome-wasp), and feel free to add one there if you'd like to write it yourself :)

## Manual deployment

Deploying a Wasp app comes down to the following:

1. Generating deployable code.
2. Deploying the API server (backend).
3. Deploying the web client (frontend).
4. Deploying a PostgreSQL database and keeping it running.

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

### 2. Deploying the API Server

There's a Dockerfile that defines an image for building the server in the `.wasp/out` directory.

To run the server in production, deploy this Docker image to a hosting provider and make sure the required env variables are correctly set up. Usually, you use the provider's dashboard UI or a CLI tool to set up these env variables. For a concrete example of building and running the image with Docker, including the env file and starting the database first, see the [manual deployment steps](./self-hosted.md#manual-deployment).

Check the [required server env variables](../env-vars.md#server-env-vars) and make sure they are set up for your server.

While these are the general instructions on deploying the server anywhere, we also have more detailed [guides](#guides) for some providers, so check them out if you are deploying to one of those providers.

### 3. Deploying the Web Client

<BuildingTheWebClient />

The command above will build the web client and put it in the `.wasp/out/web-app/build` directory, including the `200.html` file at the root that acts as the SPA fallback.

Since the result of building is just a bunch of static files, you can now deploy your web client to any static hosting provider (e.g. Netlify, Cloudflare, ...) by deploying the contents of `.wasp/out/web-app/build/`.

### 4. Deploying the Database

Any PostgreSQL database will do, as long as you provide the server with the correct `DATABASE_URL` env var and ensure that the database is accessible from the server. If your database provider gives you a pooled and a direct connection string, read [Connection poolers](../database.md#connection-poolers) to choose which one to use.
