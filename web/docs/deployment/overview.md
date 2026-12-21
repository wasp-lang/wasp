---
title: "Deployment overview: the parts of a Wasp app"
sidebar_label: Overview
description: "A deployed Wasp app has two parts: a Docker image that contains the React client and the Node.js server, and a PostgreSQL database."
---

# Deployment overview

After developing your app locally on your machine, the next step is to deploy it to the web so that others can access it.

In this section, we'll walk you through the steps to deploy your Wasp app.

### Wasp app structure

Before we start, let's understand what Wasp generates when it builds your app.

What we call a "Wasp app" consists of two parts:

- **Your app**, which runs as a single Node.js process on a single address:
  - The **client** is what your users see and interact with. It's a single-page application (SPA), built using [React](https://react.dev/).
  - The **server** is the backend of your app, built using [Express](https://expressjs.com/). It sends the client's files to the browser, answers its requests, and interacts with the database.
  - Wasp generates a `Dockerfile` that builds both of them into one image, so you can deploy your app anywhere where Docker is supported.

- **The database**:
  - Wasp uses [PostgreSQL](https://www.postgresql.org/) as its production database.
  - You can host the database on your own server or use a cloud service.

```mermaid
flowchart LR
  browser["Your users"] -- "https://myapp.com" --> app
  subgraph app["Your app (Docker image)"]
    direction TB
    client["Client files"]
    server["Server"]
  end
  app --> db[("PostgreSQL")]
```

The client and the server always run together, on the same address. Wasp doesn't support hosting them separately, like the client on a static host and the server on a different domain.

We'll show you different ways of how to deploy your app in the [deployment methods](./methods/overview.md) section.

Your app needs to be able to communicate with the database, we'll show you how to set that up using [env variables](./env-vars.md).

### Deploying your app

In the following sections, we'll go through all the different things you need to know about deployment:

- How [env variables](./env-vars.md) work in production - they are different than using .env files in development.
- Production [database setup](./database.md) - how migrations work, how to connect to the database, etc.
- Different deployment methods (using [Wasp's CLI](./methods/wasp-deploy/overview.md), [cloud services](./methods/cloud-providers.md), [self-hosting](./methods/self-hosted.md), etc.)
- How to [set up CI/CD](./ci-cd.md) for your app - automatically deploy your app when you push to your Git repository.
- Some [extras](./extras.md) like custom domains, CDN, etc.
