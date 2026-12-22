---
title: "Fly.io: deploy a Wasp app with a single command"
sidebar_label: Fly.io
description: Deploy a Wasp app to Fly.io with wasp deploy fly launch, which creates your app and its database. Then add a custom domain and server secrets.
---

import { Required } from '@site/src/components/Tag';
import LaunchCommandEnvVars from './_launch-command-env-vars.md'
import CiCdMention from './_ci-cd-mention.md'
import FlyDbOptions from './_fly-db-options.md'

# Fly.io

[Fly.io](https://fly.io/) is a platform for running containerized apps and microservices on servers around the world. It makes deploying and managing your apps straightforward with minimal setup.

## Prerequisites

To deploy to Fly.io using Wasp CLI:

1. Create a [Fly.io](https://fly.io/) account

1. Add a payment method to your Fly.io account and [upgrade from Fly's Free plan](https://docs.fly.io/about/free-plan), if Fly asks you to. Wasp creates two Fly apps: one for your whole Wasp app, and one for its database.

1. Install the [`fly` CLI](https://docs.fly.io/flyctl/install) on your machine.

## Deploying

Using the Wasp CLI, you can easily deploy a new app to [Fly.io](https://fly.io) with just a single command:

```shell
wasp deploy fly launch my-wasp-app iad
```

<small>
  Please do not CTRL-C or exit your terminal while the commands are running.
</small>

Two things to keep in mind:

1. Your app name (for example `my-wasp-app`) must be **unique** across all of Fly or deployment will fail.

1. If your account is a member of **more than one organization** on Fly.io, you will need to specify under which one you want to execute the command. To do that, provide an additional `--org <org-slug>` option. You can find out the names (slugs) of your organizations by running `fly orgs list`.

The `launch` command uses the app basename `my-wasp-app` and deploys it to the `iad` region (`iad` is short for _Ashburn, Virginia (US)_). Read more about [Fly.io regions](#flyio-regions).

The basename is used to create two apps in your Fly dashboard:

- `my-wasp-app-server`, which serves your whole app, both the client and the server. Its address is `https://my-wasp-app-server.fly.dev`.
- `my-wasp-app-db`, the database.

You'll notice that Wasp creates a new file in your project root directory, `fly-app.toml`. You should include it in your version control so that you can deploy your app with a single command in the future.

:::note
If you deployed your app with Wasp 0.26 or older, you have separate Fly apps for the client and the server. Follow [the migration guide](../../../migration-guide.md#one-service) before you deploy again.
:::

<LaunchCommandEnvVars />

If your app requires any additional environment variables, use the `wasp deploy fly cmd secrets set` command. Read more in the [API Reference](#flyio-cli-environment-variables) section.

<CiCdMention />

## Using a Custom Domain For Your App {#custom-domain}

Setting up a custom domain is a three-step process:

1. You need to add your domain to your Fly app. You can do this by running:

```shell
wasp deploy fly cmd certs create mycoolapp.com
```

:::note Use Your Domain
Make sure to replace `mycoolapp.com` with your domain in all of the commands mentioned in this section.
:::

This command will output the instructions to add the DNS records to your domain. It will look something like this:

```shell-session
You can direct traffic to mycoolapp.com by:

1: Adding an A record to your DNS service which reads

    A @ 66.241.1XX.154

You can validate your ownership of mycoolapp.com by:

2: Adding an AAAA record to your DNS service which reads:

    AAAA @ 2a09:82XX:1::1:ff40
```

2. You need to add the DNS records for your domain:

   _This will depend on your domain provider, but it should be a matter of adding an A record for `@` and an AAAA record for `@` with the values provided by the previous command._

3. You need to set your domain as [the address of your app](../../env-vars.md#app-address):

```shell
wasp deploy fly cmd secrets set WASP_WEB_CLIENT_URL=https://mycoolapp.com WASP_SERVER_URL=https://mycoolapp.com
```

<small>
  Wasp uses this address for the links in your emails and for social login. If your app has social login, also update the callback URLs in your providers' settings.
</small>

4. If your app has [prerendered pages](../../../advanced/prerendering.md), add your domain to the `fly-app.toml` file in your project and deploy again, so those pages show it:

```toml title="fly-app.toml"
[build.args]
  WASP_WEB_CLIENT_URL = "https://mycoolapp.com"
```

That's it, your app should be available at `https://mycoolapp.com`!

### Adding a `www` Subdomain

If you'd also like to access your app at `https://www.mycoolapp.com`, you can generate certificates for the `www` subdomain.

```shell
wasp deploy fly cmd certs create www.mycoolapp.com
```

Once you do that, you will need to add another DNS record for your domain. It should be a CNAME record for `www` with the value of your root domain.
Here's an example:

| Type  | Name | Value         | TTL  |
| ----- | ---- | ------------- | ---- |
| CNAME | www  | mycoolapp.com | 3600 |

With the CNAME record (Canonical name), you are assigning the `www` subdomain as an alias to the root domain.

Your app should now be available both at the root domain `https://mycoolapp.com` and the `www` sub-domain `https://www.mycoolapp.com`.

:::note
The links in your emails and social login always use the domain from `WASP_WEB_CLIENT_URL`. Browsers also keep the sessions of each domain separate, so a user who logs in on one domain isn't logged in on the other.
:::

## Environment Variables {#flyio-cli-environment-variables}

### Server Secrets

If your app requires any other server-side environment variables (like social auth secrets), you can set them:

1. Initially, in the `launch` or `setup` commands with the [`--server-secret` option](#fly-launch-environment-variables)
2. After the app has already been deployed by using the `secrets set` command:

    ```
    wasp deploy fly cmd secrets set GOOGLE_CLIENT_ID=<...> GOOGLE_CLIENT_SECRET=<...>
    ```

### Client Environment Variables

If you've added any [client-side environment variables](../../../advanced/env-vars.md#client-env-vars) to your app, pass them to the terminal session before running a deployment command, for example:

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy fly launch my-wasp-app iad
```

or

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy fly deploy
```

Please note that you should do this for **every deployment**, not just the first time you set up the variables. One way to make sure you don't forget to add them is to create a `deploy` script in your `package.json` file:

```json title="package.json"
{
  "scripts": {
    "deploy": "REACT_APP_ANOTHER_VAR=somevalue wasp deploy fly deploy"
  }
}
```

Then you can run `npm run deploy` to deploy your app.

## Fly.io Regions

> Fly.io runs applications physically close to users: in datacenters around the world, on servers we run ourselves. You can deploy apps in regions worldwide, so your users in Tokyo, São Paulo, or Amsterdam connect to the nearest server through our global Anycast network.

<small>
  Read more on [Fly.io regions in the Fly docs](https://docs.fly.io/reference/regions).
</small>

You can find the list of all available Fly regions by running:

```shell
fly platform regions
```

## Multiple Fly.io Organizations

If you have multiple organizations, you can specify a `--org` option. For example:

```shell
wasp deploy fly launch my-wasp-app iad --org hive
```

## Building Locally

Fly.io offers support for both **locally** built Docker containers and **remotely** built ones. However, for simplicity and reproducibility, the CLI defaults to the use of a remote Fly.io builder.

If you want to build locally, supply the `--build-locally` option to `wasp deploy fly launch` or `wasp deploy fly deploy`.

#### Using a custom PostgreSQL database

Wasp creates new Fly.io databases with PostgreSQL 18, the same major version Wasp uses during development. It uses the `flyio/postgres-flex:18` image, which already includes PostGIS, so you only need to [enable the extension](../../../features/data/prisma-file.md#postgresql-extensions). If your app needs another PostgreSQL image, for example, to add an extension such as pgvector, use `--db-image <docker-image>`.

Your custom PostgreSQL image must be compatible with Fly.io, as their platform has some requirements to work properly. Since these requirements are not readily documented, an easy way to ensure compatibility is to base your custom image off the official Fly.io PostgreSQL image: [`flyio/postgres-flex`](https://hub.docker.com/r/flyio/postgres-flex).

For example, this image adds pgvector:

```dockerfile title="postgres.Dockerfile"
# Fly.io only has amd64 machines.
FROM --platform=linux/amd64 flyio/postgres-flex:18

RUN apt-get update -y \
  && apt-get install -y postgresql-$PG_MAJOR_VERSION-pgvector \
  && apt-get clean -y
```

Build the image and push it to a public registry like Docker Hub, so Fly.io can pull it:

```shell
docker login
docker build --file postgres.Dockerfile --tag <dockerhub-username>/<image-name> --push .
```

Then pass `<dockerhub-username>/<image-name>` as the `--db-image`.

:::tip
You only need to specify the Docker image once, when creating the database:

```shell
wasp deploy fly create-db <region> --db-image <custom-postgres-image>
wasp deploy fly launch <app-name> <region> --db-image <custom-postgres-image>
```
:::

## API Reference

### `launch`

`launch` is a convenience command that runs `setup`, `create-db`, and `deploy` in sequence.

```shell
wasp deploy fly launch <app-name> <region>
```

It accepts the following arguments:

- `<app-name>` <Required />

  The name of your app.

- `<region>`  <Required />

  The region where your app will be deployed. Read how to find [the available regions](#flyio-regions).

Running `wasp deploy fly launch` is the same as running the following commands:

```shell
wasp deploy fly setup <app-name> <region>
wasp deploy fly create-db <region>
wasp deploy fly deploy
```

#### Database options

<FlyDbOptions />

#### Environment Variables {#fly-launch-environment-variables}

##### Server

If you are deploying an app that requires any other environment variables (like social auth secrets), you can set them with the `--server-secret` option:

```
wasp deploy fly launch my-wasp-app iad --server-secret GOOGLE_CLIENT_ID=<...> --server-secret GOOGLE_CLIENT_SECRET=<...>
```

##### Client

If you've added any [client-side environment variables](../../../advanced/env-vars.md#client-env-vars) to your app, pass them to the terminal session before running the `launch` command, for example:

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy fly launch my-wasp-app iad
```

### `setup`

The `setup` command registers your app on Fly, and sets up needed environment variables.
It only needs to be run once, when initially creating the app. It does _not_ trigger a deploy.

```shell
wasp deploy fly setup <app-name> <region>
```

It accepts the following arguments:

- `<app-name>` <Required />

  The name of your app.

- `<region>` <Required />

  The region where your app will be deployed. Read how to find [the available regions](#flyio-regions).

After running `setup`, Wasp creates a new file in your project root directory: `fly-app.toml`.
You should include it in your version control.

You **can edit the `fly-app.toml` file** to further configure your Fly deployment. Wasp will use it when you run `deploy`.

If you want to maintain multiple apps, you can add the `--fly-toml-dir <abs-path>` option to point to different directories, like "dev" or "staging".

:::caution Execute Only Once
You should only run `setup` once per app. Wasp CLI skips creating the app if `fly-app.toml` already exists.
:::

### `create-db`

The `create-db` command creates a new database for your app.

```shell
wasp deploy fly create-db <region>
```

It accepts the following arguments:

- `<region>` <Required />

  The region where your app will be deployed. Read how to find [the available regions](#flyio-regions).

#### Database options

<FlyDbOptions />

:::caution Execute Only Once
You should only run `create-db` once per app. If you run it multiple times, it creates multiple databases, but your app needs only one.
:::

### `deploy`

```shell
wasp deploy fly deploy
```

The `deploy` command builds your app and pushes it live.

Run this command whenever you want to **update your deployed app** with the latest changes:

```shell
wasp deploy fly deploy
```

If you've added any [client-side environment variables](../../../advanced/env-vars#client-env-vars) to your app, pass them to the terminal session before running the `deploy` command, for example:

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy fly deploy
```

You must specify your client-side environment variables every time you redeploy with the above command [to ensure they are included in the build process](../../env-vars.md#client-env-vars).

Your [prerendered pages](../../../advanced/prerendering.md) show your app's address wherever they use [`useApiUrl`](../../../advanced/accessing-app-config.md#full-url) or `useMcpServerUrl`. Wasp uses your app's `fly.dev` address for them. If your app has [its own domain](#custom-domain), set it in the `fly-app.toml` file in your project, because Fly doesn't show the values of secrets and Wasp can't read it from your app:

```toml title="fly-app.toml"
[build.args]
  WASP_WEB_CLIENT_URL = "https://mycoolapp.com"
```

### `cmd`

If you want to run arbitrary Fly commands (for example `fly secrets list`) on your app, here's how to do it:

```shell
wasp deploy fly cmd secrets list
```
