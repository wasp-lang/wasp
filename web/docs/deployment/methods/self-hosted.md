---
title: "Self-hosted: deploy Wasp by guide or by hand"
sidebar_label: Self-hosted
description: Deploy a Wasp app to your own server with the CapRover, Coolify or Docker guides, or with manual steps for the build, database, reverse proxy and domain.
---

import { ImgWithCaption } from '@site/blog/components/ImgWithCaption'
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

1. From your **app's code**, let Wasp build a **server app** and a **client app**.
1. Set up the **server environment variables** on the server.
1. Run a **database** on the server or use a managed database service.
1. Run the **server app** on the server, with or without Docker.
1. Serve the **client app** with a static file server.
1. Set up a **reverse proxy** on the server to be able to use a domain name with HTTPS for your app.

<ImgWithCaption source="/img/docs/deployment/methods/self-hosted/self-hosting.png" alt="One of many possible self-hosting setups" caption="One possible self-hosting setup" />

### Steps

1. Install [Docker](https://docs.docker.com/engine/install/), [Node.js](https://github.com/nvm-sh/nvm) and [Wasp CLI](/getting-started/quick-start.md#installation).
2. Get your **app's source code**.
   - We recommend using Git to clone your app's repository and then pulling the latest changes when you want to deploy a new version. You can use any other method to get your app's code on the server.
3. Install dependencies with **`wasp install`** and build your app with **`wasp build`**.
4. Start the **database** on the server or use a managed database service.
   - We usually run the database in Docker on the same server, but you can run the database directly on the server.
   - You can also use a managed database service which you can connect to from your server. This is a great option if you don't want to manage the database yourself, but it can be more expensive.
   - Start the database before the server app. For apps with entities, the generated server applies pending database migrations when it starts, so it exits if it can't connect to PostgreSQL.
5. Build and run the **server app**.
   - Wasp gives you a `Dockerfile` in the `.wasp/out` directory that you can use to build and run the server app.
   - From your project root, build the Docker image using `.wasp/out` as the build context:
     ```shell
     docker build -t myapp-server .wasp/out
     ```
   - Create an env file (for example, `.env.production`) with your server env variables: `DATABASE_URL`, `WASP_WEB_CLIENT_URL`, `WASP_SERVER_URL`, and `PORT=3001`. Make sure `DATABASE_URL` is reachable from inside the container: `localhost` refers to the container itself, not the host, so use the database container's name on a shared Docker network, the host's IP address, or the managed database's host. Keep `PORT` set to `3001` so it matches the container port below.
   - Run the image:
     ```shell
     docker run -d --name myapp-server --env-file .env.production -p 127.0.0.1:3001:3001 myapp-server
     ```
     Publishing to `127.0.0.1` keeps the server reachable only from the Docker host, so clients must go through the reverse proxy. If your reverse proxy runs elsewhere, change the host address and port mapping, and make sure the server port isn't exposed without HTTPS.
   - We are using Docker to run the server app, but you can run it without Docker if you prefer - just make sure to replicate the setup in the `Dockerfile`.
6. Build the **client app** into static files.
   <!-- TODO: we should change this link to the new place where we talk about how the client is built -->
   - You should [build the client app](./cloud-providers.md#3-deploying-the-web-client) into static files. The build output will be in the `.wasp/out/web-app/build` directory.
7. Install and set up a **reverse proxy** to serve your client and server apps.
   - There are many great choices for reverse proxies, like [Nginx](https://www.nginx.com/), [Caddy](https://caddyserver.com/), and [Traefik](https://traefik.io/).
   - Make sure to set up the reverse proxy to serve the client app's static files and to proxy requests to the server app.
8. Point your **domain(s)** to your server's IP address.
   - We recommend setting `myapp.com` for the client and `server.myapp.com` for the server.
   - The reverse proxy should serve the client app on `myapp.com` and proxy requests to the server app on `server.myapp.com`. Make sure your [env variables](../env-vars.md) are using these client and server URLs.

## Database setup

By default, our self-hosted deployment methods run the **database on your server**. When you run the database on your server, you need to take care of backups, updates, and scaling. We suggest setting up [PostgreSQL periodic backups](https://www.postgresql.org/docs/current/backup.html) and/or taking snapshots of your server's disk. In case something bad happens to your server, you can restore your database from the backups.

If you prefer not to manage the database yourself, you can use a **managed database service**. The service provider takes care of backups, updates, and scaling for you but it can be more expensive than running the database on your server. Some popular managed database services are [AWS RDS](https://aws.amazon.com/rds/), [DigitalOcean Managed Databases](https://www.digitalocean.com/products/managed-databases/), and [Supabase](https://supabase.io/). If the service gives you a pooled and a direct connection string, read [Connection poolers](../database.md#connection-poolers) to choose which one to use.
