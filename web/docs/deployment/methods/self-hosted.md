---
title: "Self-hosted: deploy Wasp by guide or by hand"
sidebar_label: Self-hosted
description: Deploy a Wasp app to your own server with the CapRover, Coolify or Docker guides, or with manual steps for the build, database, reverse proxy and domain.
---

import { CardLink } from '@site/src/components/CardLink'

# Self-hosted

If you have your server or rent out a server, you can self-host your Wasp apps. Self-hosting your apps gives you full control over your apps and their data. It can be more cost-effective than a cloud provider since you can deploy multiple apps on a single server. However, you'll need to manage the server yourself, which can be time-consuming and require some technical knowledge.

## Guides

We have step-by-step guides for deploying your Wasp app on your server with different methods. Check out the guides below:

<CardLink to="../../guides/deployment/self-hosted/caprover" kind="guide" title="Deploying Wasp with Caprover on your server" description="Uses Caprover, Github Actions, Github Container Registry" />

<CardLink to="../../guides/deployment/self-hosted/coolify" kind="guide" title="Deploying Wasp with Coolify on your server" description="Uses Coolify, Github Actions, Github Container Registry" />

<CardLink to="../../guides/deployment/self-hosted/vps" kind="guide" title="Deploying Wasp with Docker on your server" description="Uses Ubuntu, Git, Caddy, Docker" />

If your desired provider isn't on the list, no worries, you can still deploy your app - it just means we don't yet have a step-by-step guide for you to follow.
Feel free to [open a PR](https://github.com/wasp-lang/wasp/new/release/web/docs/guides/deployment/self-hosted) if you'd like to write one yourself :)

## Manual deployment

We will show you a general overview of the architecture of a self-hosted Wasp app and the steps you need to take to deploy your app on your server. This is a more manual process than using the guides above, but it gives you more control over your deployment and you'll learn how everything works. If you are looking for a more guided deployment, check out the guides above.

### What you'll need

To successfully self-host your Wasp app, you need to have the following:

- A server with a public IP address. There are many cloud providers you can use to rent a server. Some popular ones are [AWS](https://aws.amazon.com/ec2/), [DigitalOcean](https://www.digitalocean.com/), [OVH](https://www.ovhcloud.com/en/vps/), and [Hetzner](https://www.hetzner.com/cloud/).

- A domain name, for example, `myapp.com` (needed for HTTPS support).

### Architecture

To self-host your Wasp app, you'll follow these general steps:

1. From your **source code**, let Wasp build a Docker image with your **app**.
1. Set up the **server environment variables** on the server.
1. Run a **database** on the server or use a managed database service.
1. Run your **app** on the server, with or without Docker.
1. Set up a **reverse proxy** on the server to be able to use a domain name with HTTPS for your app.

This is one possible self-hosting setup:

```mermaid
flowchart TB
  users["Your users"] -- "https://myapp.com" --> proxy
  subgraph host["Your server"]
    proxy["Reverse proxy"] --> app
    subgraph docker["Docker"]
      app["Your app"] --> db[("Database")]
    end
  end
```

### Steps

1. Install [Docker](https://docs.docker.com/engine/install/), [Node.js](https://github.com/nvm-sh/nvm) and [Wasp CLI](/getting-started/quick-start.md#installation).
2. Get your **app's source code**.
   - We recommend using Git to clone your app's repository and then pulling the latest changes when you want to deploy a new version. You can use any other method to get your app's code on the server.
3. Install dependencies with **`wasp install`** and build your app with **`wasp build`**.
4. Build the Docker image of your **app** and run it.
   - Wasp gives you a `Dockerfile` in the `.wasp/out` directory that builds your whole app, both the client and the server.
   - If you use client env vars, [pass them when you build the image](../env-vars.md#client-env-vars).
   - When you run the image, you need to set up the server env variables. You can do this with a `.env` file or by passing the env variables directly to the `docker run` command.
   - You can also [run your app without Docker](./cloud-providers.md#without-docker) if you prefer.
5. Start the **database** on the server or use a managed database service.
   - We usually run the database in Docker on the same server, but you can run the database directly on the server.
   - You can also use a managed database service which you can connect to from your server. This is a great option if you don't want to manage the database yourself, but it can be more expensive.
6. Install and set up a **reverse proxy** that forwards requests to your app.
   - There are many great choices for reverse proxies, like [Nginx](https://www.nginx.com/), [Caddy](https://caddyserver.com/), and [Traefik](https://traefik.io/).
   - If you use [WebSockets](../../features/websockets.md), make sure that the proxy forwards them too. Caddy and Traefik do it by default.
   - Make sure that the proxy sets the `X-Forwarded-Host` header, or keeps the original `Host` header. Wasp uses it to find out which domain a user is on when they log in with a provider like Google.
7. Point your **domain** to your server's IP address.
   - Set [`WASP_WEB_CLIENT_URL`](../env-vars.md#app-address) to it, for example `https://myapp.com`.

When you stop your app to deploy a new version, give it 30 seconds to finish the requests and [Jobs](../../features/jobs.md) in progress, for example with `docker stop -t 30`.

## Database setup

By default, our self-hosted deployment methods run the **database on your server**. When you run the database on your server, you need to take care of backups, updates, and scaling. We suggest setting up [PostgreSQL periodic backups](https://tembo.io/docs/getting-started/postgres_guides/how-to-backup-and-restore-a-postgres-database) and/or taking snapshots of your server's disk. In case something bad happens to your server, you can restore your database from the backups.

If you prefer not to manage the database yourself, you can use a **managed database service**. The service provider takes care of backups, updates, and scaling for you but it can be more expensive than running the database on your server. Some popular managed database services are [AWS RDS](https://aws.amazon.com/rds/), [DigitalOcean Managed Databases](https://www.digitalocean.com/products/managed-databases/), and [Supabase](https://supabase.io/). If the service gives you a pooled and a direct connection string, read [Connection poolers](../database.md#connection-poolers) to choose which one to use.
