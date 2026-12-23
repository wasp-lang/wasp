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

### Deploying your app

In the following sections, we'll go through all the different things you need to know about deployment:

- How [env variables](./env-vars.md) work in production - they are different than using .env files in development.
- Production [database setup](./database.md) - how migrations work, how to connect to the database, etc.
- Different deployment methods (using [Wasp's CLI](./methods/wasp-deploy/overview.md), [cloud services](./methods/cloud-providers.md), [self-hosting](./methods/self-hosted.md), etc.)
- How to [set up CI/CD](./ci-cd.md) for your app - automatically deploy your app when you push to your Git repository.
- Some [extras](./extras.md) like custom domains, CDN, etc.
