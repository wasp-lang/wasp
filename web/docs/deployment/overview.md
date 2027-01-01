---
title: "Deployment overview: the three parts of a Wasp app"
sidebar_label: Overview
description: "A deployed Wasp app has three parts: a React client, an Express server and a PostgreSQL database. Host the client and server on one server or two."
---

import { ImgWithCaption } from '@site/blog/components/ImgWithCaption'

# Deployment overview

After developing your app locally on your machine, the next step is to deploy it to the web so that others can access it.

In this section, we'll walk you through the steps to deploy your Wasp app.

### Wasp app structure

Before we start, let's understand what Wasp generates when it builds your app.

What we call a "Wasp app" consists of three different parts:

- **Client app**
  - It's a single-page application (SPA), built using [React](https://react.dev/). It's what the user sees and interacts with.
  - It's usually served by some static file server or you can host it on a CDN like Cloudflare or Netlify.

- **Server app**:
  - The backend of your app, built using [Express](https://expressjs.com/) on Node.js.
  - It handles requests from the client app, interacts with the database, and returns responses.
  - It comes with a ready-to-use `Dockerfile` so you can easily package it and deploy it anywhere where Docker is supported.

- **Database**:
  - Wasp uses [PostgreSQL](https://www.postgresql.org/) as its production database.
  - You can host the database on your own server or use a cloud service.

<ImgWithCaption source="/img/docs/deployment/overview/wasp-app-flow.gif" alt="Wasp app structure" caption="Data flow in a typical deployed Wasp app where all three parts are deployed separately" />

The thing to take away from this: the client app and server app are separate applications that communicate with each other over HTTP. This means you can deploy them on the same or different servers, depending on your needs.

We'll show you different ways of how to deploy your app in the [deployment methods](./methods/overview.md) section.

Server needs to be able to communicate with the database, we'll show you how to set that up using [env variables](./env-vars.md).

### Deploying parts independently

You can deploy all three parts together with one provider, or put each part on a different provider. The parts communicate over HTTP and PostgreSQL, so mixing providers works as long as these constraints are met:

- **Client app (static files):** Deploy the built `web-app/build` files to any static host or CDN, such as [Netlify](https://www.netlify.com/), [Cloudflare Pages](https://pages.cloudflare.com/), or [Vercel](https://vercel.com/). It needs to know the server's public URL through `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL` as described in [env variables](./env-vars.md).
- **Server app (Node.js):** Deploy the generated server app with its `Dockerfile` to any host that runs a Node.js process or Docker container, such as [Fly.io](https://fly.io/), [Railway](https://railway.com/), or [Render](https://render.com/). It must be able to reach the database and have the server env variables set. If your host runs many instances or serverless functions, consider a pooled database connection as described in [Connection poolers](../guides/deployment/database/connection-poolers.md).
- **Database (PostgreSQL):** Use any PostgreSQL host reachable from the server, such as [Supabase](../guides/deployment/database/supabase.md), [Neon](https://neon.tech/), [Prisma Postgres](https://www.prisma.io/postgres), or a database on your own server. If your provider gives you pooled and direct connection strings, read [Connection poolers](./database.md#connection-poolers) before setting `DATABASE_URL`.

For provider-specific steps, see the [cloud provider guides](./methods/cloud-providers.md), the [self-hosted guides](./methods/self-hosted.md), or the [database guides](../guides/deployment/database/).

### Deploying your app

In the following sections, we'll go through all the different things you need to know about deployment:

- How [env variables](./env-vars.md) work in production - they are different than using .env files in development.
- Production [database setup](./database.md) - how migrations work, how to connect to the database, etc.
- Different deployment methods (using [Wasp's CLI](./methods/wasp-deploy/overview.md), [cloud services](./methods/cloud-providers.md), [self-hosting](./methods/self-hosted.md), etc.)
- How to [set up CI/CD](./ci-cd.md) for your app - automatically deploy your app when you push to your Git repository.
- Some [extras](./extras.md) like custom domains, CDN, etc.
