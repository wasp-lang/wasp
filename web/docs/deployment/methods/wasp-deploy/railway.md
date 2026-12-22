---
title: "Railway: deploy a Wasp app with a single command"
sidebar_label: Railway
description: Deploy a Wasp app to Railway with wasp deploy railway launch, which sets up your app and a Postgres database. Then add a custom domain and env vars.
---

import { Required } from '@site/src/components/Tag';
import LaunchCommandEnvVars from './_launch-command-env-vars.md'
import CustomPostgresOption from './_railway-custom-postgres-option.md'
import CiCdMention from './_ci-cd-mention.md'

# Railway

[Railway](https://railway.com/) is a cloud development platform that streamlines building and deploying applications with built-in support for databases and services. It offers an intuitive interface and automates infrastructure.

## Prerequisites

To deploy to Railway using Wasp CLI:

1. Create a [Railway](https://railway.com/) account.

1. Install the [`railway` CLI](https://docs.railway.com/guides/cli#installing-the-cli) on your machine.

## Deploying

Using the Wasp CLI, you can easily deploy a new app to Railway with a single command:

```shell
wasp deploy railway launch my-wasp-app
```

<small>
  Please do not CTRL-C or exit your terminal while the commands are running.
</small>

Keep in mind that:

1. Your project name (for example `my-wasp-app`) must be unique across all your Railway projects or deployment will fail (this is a current limitation of the Wasp CLI and Railway integration [#2926](https://github.com/wasp-lang/wasp/issues/2926)).

1. If you are a member of multiple Railway workspaces, the CLI will prompt you to select the workspace under which you want to deploy your app.

Wasp creates two services in your Railway project:

- `my-wasp-app-server`, which serves your whole app, both the client and the server.
- `Postgres`, the database. It always has this name, regardless of the project name.

:::note
If you deployed your app with Wasp 0.26 or older, you have separate services for the client and the server. Follow [the migration guide](../../../migration-guide.md#one-service) before you deploy again.
:::

<LaunchCommandEnvVars />

If you have any additional environment variables that your app needs, read how to set them in the [API Reference](#railway-environment-variables) section.

<CiCdMention />

## Using a Custom Domain For Your App {#custom-domain}

Setting up a custom domain is a three-step process:

1. Add your domain to your app's service on Railway:

    - Go into the [Railway dashboard](https://railway.com/dashboard).
    - Select your project (for example `my-wasp-app`).
    - Click on your app's service (for example `my-wasp-app-server`).
    - Go to the **Settings** tab and click **Custom Domain**.
    - Enter your domain name (for example `mycoolapp.com`) and port `8080`.
    - Click **Add Domain**.

2. Update the DNS records for your domain, adding both the CNAME and the TXT record you've been given in the previous step. The CNAME record points your domain to Railway, and Railway uses the TXT record to verify that you own the domain. Your app won't be available at the domain until both are in place. _This step depends on your domain provider, consult their documentation in case of doubt._

3. Set your new domain as [the address of your app](../../env-vars.md#app-address):

    - Go to the **Variables** tab of the same service.
    - Set both `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL` to your domain (for example `https://mycoolapp.com`).

    Wasp uses this address for the links in your emails and for social login. If your app has social login, also update the callback URLs in your providers' settings.

That's it, your app should be available at `https://mycoolapp.com`!

## API Reference

### The `launch` command

`launch` is a convenience command that runs `setup` and `deploy` in sequence.

```shell
wasp deploy railway launch <project-name>
```

It accepts the following arguments:

- `<project-name>` <Required />

  The name of your project.

Running `wasp deploy railway launch` is the same as running the following commands:

```shell
wasp deploy railway setup <project-name>
wasp deploy railway deploy <project-name>
```

<CustomPostgresOption command="launch" />

#### Explicitly providing the Railway project ID

By default, Wasp CLI tries to create a new Railway project named `<project-name>`. If you want to use an existing Railway project, pass its ID with the `--existing-project-id` option:

```shell
wasp deploy railway launch <project-name> --existing-project-id <railway-project-id>
```

#### Explicitly providing the Railway Workspace

By default, Wasp CLI will prompt you to select a Railway workspace for your project. If you want to skip the prompt and provide the workspace id or name directly, use the `--workspace` option:

```shell
wasp deploy railway launch <project-name> --workspace <railway-workspace-id-or-name>
```

#### Environment Variables {#railway-launch-environment-variables}

##### Server

If you are deploying an app that requires any other environment variables (like social auth secrets), you can set them with the `--server-secret` option:

```
wasp deploy railway launch my-wasp-app --server-secret GOOGLE_CLIENT_ID=<...> --server-secret GOOGLE_CLIENT_SECRET=<...>
```

##### Client

If you've added any [client-side environment variables](../../../advanced/env-vars.md#client-env-vars) to your app, pass them to the terminal session before running the `launch` command, for example:

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy railway launch my-wasp-app
```

### The `deploy` command

The `deploy` command builds your app and deploys it to Railway.

It expects the existing service to be named `<project-name>-server`. If you originally deployed your app manually, rename its service in Railway to match before using this command. Passing `--existing-project-id` selects the project, but does not override the expected service name.

```shell
wasp deploy railway deploy <project-name>
```

It accepts the following arguments:

- `<project-name>` <Required />

  The name of your project.

Run this command whenever you want to **update your deployed app** with the latest changes:

```shell
wasp deploy railway deploy <project-name>
```

#### Explicitly providing the Railway project ID

When you run the `deploy` command, Wasp CLI will use the Railway project that's linked to the Wasp project directory. If no Railway project is linked, the command will fail asking you to run the `setup` command first.

If you are deploying your Railway app in the CI, you can pass the `--existing-project-id` option to tell Wasp CLI the Railway project ID to use for the deployment:

```shell
wasp deploy railway deploy <project-name> --existing-project-id <railway-project-id>
```

#### Client Environment Variables {#railway-deploy-client-environment-variables}

If you've added any [client-side environment variables](../../../advanced/env-vars.md#client-env-vars) to your app, pass them to the terminal session before running the `deploy` command, for example:

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy railway deploy <project-name>
```

Wasp stores them in the `WASP_CLIENT_ENV` variable of your Railway service. If you don't pass any client-side environment variable the next time you deploy, Wasp uses the stored ones. If you pass at least one, the new ones replace all of the stored ones, so pass all of them.

Railway also passes the `WASP_WEB_CLIENT_URL` variable of your service to the build, so your prerendered pages can show your app's full URL with [`useApiUrl`](../../../advanced/accessing-app-config.md#full-url).

### The `setup` command

The `setup` command creates the services for your app and its database on Railway. It also configures environment variables. It does _not_ deploy your app.

```shell
wasp deploy railway setup <project-name>
```

It accepts the following arguments:

- `<project-name>`

  The name of your project.

Your app's service is named `<project-name>-server`, and the PostgreSQL database service is named `Postgres`.

When it creates your app's service, `setup` also sets two of its settings, which keep your app running while you deploy a new version:

- A [health check](../cloud-providers.md#health-check) on `/up`, so Railway keeps the old version until the new one answers.
- A [draining time](../cloud-providers.md#time-to-stop) of 30 seconds, so your app can finish the requests and Jobs in progress before Railway stops it.

Later deploys don't change them, so you can change them in the service's **Settings** tab. If you remove the health check, each deploy takes your app down for a moment. If you shorten the draining time, Railway might stop your app in the middle of a request or a Job.

If your service existed before, `setup` leaves it as it is, so check these settings yourself.

<CustomPostgresOption command="setup" />

#### Explicitly providing the Railway project ID

By default, Wasp CLI tries to create a new Railway project named `<project-name>`. If you want to use an existing Railway project, pass its ID with the `--existing-project-id` option:

```shell
wasp deploy railway setup <project-name> --existing-project-id <railway-project-id>
```

#### Explicitly providing the Railway Workspace

By default, Wasp CLI will prompt you to select in which Railway workspace you want to create your project. If you want to skip the prompt and provide the workspace id or name directly, use the `--workspace` option:

```shell
wasp deploy railway setup <project-name> --workspace <railway-workspace-id-or-name>
```

:::caution Execute Only Once
You should only run `setup` once per app. Wasp CLI skips creating the services if they already exist.
:::

### Environment Variables {#railway-environment-variables}

#### Server Secrets

If your app requires any other server-side environment variables (like social auth secrets), you can set them:

1. Initially in the `launch` or `setup` commands with the [`--server-secret` option](#railway-launch-environment-variables)
2. After the app has already been deployed, go into the Railway dashboard and set them in the **Variables** tab of your app's service.

#### Client Environment Variables

If you've added any [client-side environment variables](../../../advanced/env-vars.md#client-env-vars) to your app, pass them to the terminal session before running a deployment command, for example:

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy railway launch my-wasp-app
```

or

```shell
REACT_APP_ANOTHER_VAR=somevalue wasp deploy railway deploy my-wasp-app
```

Wasp stores them in the `WASP_CLIENT_ENV` variable of your Railway service. If you don't pass any client-side environment variable the next time you deploy, Wasp uses the stored ones. If you pass at least one, the new ones replace all of the stored ones, so pass all of them.
