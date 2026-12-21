---
title: "Simple VPS: deploy Wasp with Docker and Caddy"
sidebar_label: Simple VPS
description: "Deploy a Wasp app to an Ubuntu VPS: run your app and PostgreSQL in Docker, handle HTTPS with Caddy, and redeploy with a script."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import { SecretGeneratorBlock } from "@site/src/components/SecretGeneratorBlock";

# Simple VPS

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.24", Caddy: "2.10.2", "Ubuntu LTS": "24.04" }} />

## Deploy Wasp to a VPS

This guide shows you how to deploy a Wasp application directly to a VPS (Virtual Private Server) using Docker and a reverse proxy.

### Prerequisites

- A VPS (e.g., from Hetzner, DigitalOcean, Linode, etc.)
- A domain name
- Basic familiarity with SSH and Linux commands

### Architecture Overview

Our deployment setup includes:

- **Ubuntu LTS** as the operating system
- **Caddy** as a reverse proxy for HTTPS and domain handling
- **Docker** for running your app and its database

### Step 1: Connect to Your Server

Connect to your server via SSH:

```bash
ssh <username>@<server-ip>
```

Usually the username is `root` if the provider doesn't specify otherwise.

### Step 2: Install Caddy

First, update your package list:

```bash
apt update
```

If Apache is installed, you may need to [uninstall it](https://askubuntu.com/a/387793) first. Check with `which apache2`.

Install Caddy following the [official Ubuntu instructions](https://caddyserver.com/docs/install#debian-ubuntu-raspbian).

After installation, visit your server's IP to see the Caddy welcome message.

### Step 3: Set Up the Firewall

Configure UFW to only allow necessary connections:

```bash
ufw default deny incoming
ufw default allow outgoing

# Allow SSH connections (do this BEFORE enabling UFW!)
ufw allow ssh
ufw show added

# Enable the firewall
ufw enable

# Allow HTTP and HTTPS
ufw allow http
ufw allow https
```

### Step 4: Install Docker

Follow the [official Docker installation guide for Ubuntu](https://docs.docker.com/engine/install/ubuntu/#install-using-the-repository).

Verify the installation:

```bash
docker run hello-world
```

### Step 5: Set Up GitHub Deploy Key

To clone from a private repository, generate an SSH key on your server:

```bash
ssh-keygen
```

Get the public key (the filename might vary depending on the key type):

```bash
cat ~/.ssh/id_ed25519.pub
```

Add this key as a deploy key at `https://github.com/<username>/<repo-name>/settings/keys/new`.

### Step 6: Clone Your Repository

```bash
git clone git@github.com:<username>/<repo-name>.git
```

### Step 7: Install Node.js

Install Node.js using nvm:

```bash
curl -o- https://raw.githubusercontent.com/nvm-sh/nvm/v0.40.3/install.sh | bash
source ~/.bashrc
nvm install {minimumNodeJsVersion}
```

### Step 8: Install Wasp CLI

Install the Wasp CLI:

```bash
npm i -g @wasp/cli
```

Confirm the Wasp CLI works by running:

```bash
wasp version
```

### Step 9: Build the Application

In your project directory, install dependencies and build the app:

```bash
wasp install
wasp build
```

### Step 10: Start the Database

Create a Docker network:

```bash
docker network create myapp-network
```

Start PostgreSQL:

```bash
docker run -d \
  --name myapp-db \
  -e POSTGRES_PASSWORD=mysecretpassword \
  -e POSTGRES_DB=myapp \
  -v postgres_data:/var/lib/postgresql \
  --network myapp-network \
  postgres:18
```

Connect to the database using `psql` to verify it's running:

```bash
docker exec -it myapp-db psql -U postgres -d myapp
```

Verify you are connected to the `myapp` database by typing `\conninfo`. You can exit `psql` by typing in `\q`.

### Step 11: Configure Your Domain

Set up a DNS A record pointing to your server IP:

- `@` (root) → your server IP (for `myapp.com`)

### Step 12: Start the App

After you ran `wasp build`, build your app's Docker image from your project directory:

```bash
docker build .wasp/out -t myapp
```

If you use [client env vars](../../../deployment/env-vars.md#client-env-vars), write them in a `.env.client.production` file in your project directory and pass them to the build:

```bash
docker build .wasp/out -t myapp --build-arg WASP_CLIENT_ENV="$(cat .env.client.production)"
```

Create an `.env.production` environment file in your project directory and add:

| Variable              | Value                                                                  |
| --------------------- | ---------------------------------------------------------------------- |
| `DATABASE_URL`        | `postgresql://postgres:mysecretpassword@myapp-db:5432/myapp`       |
| `JWT_SECRET`          | Random string at least 32 characters long: <SecretGeneratorBlock />    |
| `PORT`                | `3000`                                                                 |
| `WASP_WEB_CLIENT_URL` | `https://<your-domain>`                                                |
| `WASP_SERVER_URL`     | `https://<your-domain>`                                                |

Add any other environment variables your app needs (from `.env.server`).

Start the app's container:

```bash
docker run -d \
  --name myapp \
  --env-file .env.production \
  -p 127.0.0.1:3000:3000 \
  --network myapp-network \
  --restart unless-stopped \
  myapp
```

:::note
We bind the app to `127.0.0.1:3000` to ensure it is only accessible from the server itself, not directly from the internet.
:::

Verify it's running:

```bash
curl -I http://localhost:3000/api/up
```

You should see a `200 OK` HTTP status code.

### Step 13: Configure Caddy

Edit the Caddyfile at `/etc/caddy/Caddyfile`:
```caddyfile
myapp.com {
    reverse_proxy localhost:3000
}
```

Reload Caddy:
```bash
sudo systemctl reload caddy
```

Your app should now be accessible at `https://myapp.com`!

### Redeploying Updates

Create a deployment script:

```bash title="redeploy.sh"
#!/bin/bash

set -e

APP_DIR="your-app-name"
APP_NAME="myapp"

echo "Pulling latest changes..."
cd ~/"$APP_DIR"
git pull

echo "Building Wasp project..."
wasp install
wasp build

echo "Building Docker image..."
# If you use client env vars, add:
#   --build-arg WASP_CLIENT_ENV="$(cat .env.client.production)"
docker build .wasp/out -t $APP_NAME

echo "Stopping the old version..."
# It gets 30 seconds to finish the requests and Jobs in progress.
docker stop -t 30 $APP_NAME && docker rm $APP_NAME || true

echo "Starting the new version..."
docker run -d --name $APP_NAME --env-file .env.production -p 127.0.0.1:3000:3000 --network myapp-network --restart unless-stopped $APP_NAME
```

Make it executable and run:

```bash
chmod +x redeploy.sh
./redeploy.sh
```

### Minimizing Downtime

Configure Caddy to retry connections during restarts:

```caddyfile
myapp.com {
    reverse_proxy localhost:3000 {
        health_uri /api/up
        lb_try_duration 30s
    }
}
```

This makes Caddy wait up to 30 seconds for your app to become available again.
