---
title: "Fly.io: deploy a Wasp app and database by hand"
sidebar_label: Fly.io
description: Deploy a Wasp app and its database to Fly.io by hand with the fly CLI, or let Wasp Deploy do it with one command.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";
import AddExternalAuthEnvVarsReminder from './_addExternalAuthEnvVarsReminder.md'
import { SecretGeneratorBlock } from '@site/src/components/SecretGeneratorBlock'

# Fly.io

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.24", "Fly.io": new Date("2026-04-06") }} />

## Automatic Deployment

We recommend that you use [Wasp Deploy](../../../deployment/methods/wasp-deploy/fly.md) to deploy your Wasp app to Fly.io. Wasp CLI automates deploying your app and its database with one command.

## Manual Deployment

This guide shows you how to deploy your Wasp app and provision a database for it on Fly.io.

### Prerequisites

To get started, follow these steps:

1. Create a [Fly.io](https://fly.io/) account,
1. Install the [`fly` CLI](https://docs.fly.io/flyctl/install),
1. Log in with the `fly` CLI.

You can check if you are logged in with `fly auth whoami`, and if you are not, you can log in with `fly auth login`.

### Set Up a Fly.io App

:::info
You need to do this only once per Wasp app.
:::

Unless you already have a Fly.io app that you want to deploy to, let's create a new Fly.io app.

After you have [built the app](../../../deployment/methods/cloud-providers.md#1-generating-deployable-code), position yourself in the `.wasp/out/` directory:

```shell
cd .wasp/out
```

Next, run the launch command to set up a new app and create a `fly.toml` file:

```bash
fly launch --remote-only
```

This will ask you a series of questions, such as asking you to choose a region and whether you'd like a database.

- Say **yes** to **Would you like to set up a PostgreSQL database now?** and select **Development**. Fly.io will set a `DATABASE_URL` for you.
- Say **no** to **Would you like to deploy now?** (and to any additional questions).

  We still need to set up several environment variables.

Some apps need more database memory than the **Development** preset provides. If yours does, choose a database setup with more memory. See Fly.io's [VM size documentation](https://docs.fly.io/flyctl/cmd/fly_platform_vm-sizes) for the available options.

:::info What if the database setup fails?
If your attempts to initiate a new app fail for whatever reason, then you should run `fly apps destroy <app-name>` before trying again. Fly does not allow you to create multiple apps with the same name.

<details>
  <summary>
    What does it look like when your DB is deployed correctly?
  </summary>

  <div>
    <p>When your DB is deployed correctly, you'll see it in the <a href="https://fly.io/dashboard">Fly.io dashboard</a>:</p>

    <img width="662" alt="image" src="/img/docs/guides/deployment/cloud-providers/flyio/fly-db.png" />
  </div>
</details>

:::

Next, let's copy the `fly.toml` file up to our Wasp project dir for safekeeping.

```shell
cp fly.toml ../../
```

Open the copied file and make these changes:

```toml title="fly.toml"
# ...
# highlight-start
# Gives your app time to finish the requests and Jobs in progress when it stops.
# Put it at the top of the file, before the first section.
kill_timeout = '30s'
# highlight-end

[http_service]
  # highlight-next-line
  internal_port = 8080
  # ...
  # highlight-start
  # Keeps your app running when it gets no requests. Your Jobs need this.
  min_machines_running = 1

  [[http_service.checks]]
    grace_period = '30s'
    interval = '15s'
    method = 'GET'
    path = '/api/up'
    timeout = '5s'
  # highlight-end
```

Next, add a few more environment variables for the server code. Your app's URL is `https://<app-name>.fly.dev`, unless you use a [custom domain](../../../deployment/extras.md#custom-domain-setup).

```bash
fly secrets set PORT=8080
fly secrets set JWT_SECRET=<random_string_at_least_32_characters_long>
fly secrets set WASP_WEB_CLIENT_URL=<url_of_your_app>
fly secrets set WASP_SERVER_URL=<url_of_your_app>
```

We can help you generate a `JWT_SECRET`:<br/><SecretGeneratorBlock />

<AddExternalAuthEnvVarsReminder />

If you want to make sure you've added your secrets correctly, run `fly secrets list` in the terminal. Note that you will see hashed versions of your secrets to protect your sensitive data.

### Deploy to a Fly.io App

While still in the `.wasp/out/` directory, run:

```bash
fly deploy --remote-only --config ../../fly.toml
```

This will build and deploy your whole Wasp app on Fly.io to `https://<app-name>.fly.dev` 🤘🎸

If you use [client env vars](../../../deployment/env-vars.md#client-env-vars), pass them every time you deploy:

```bash
fly deploy --remote-only --config ../../fly.toml \
  --build-arg WASP_CLIENT_ENV="$(cat ../../.env.client.production)"
```

Additionally, some useful `fly` commands:

```bash
fly logs
fly secrets list
fly ssh console
```

### Redeploying After Wasp Builds

When you rebuild your Wasp app (with `wasp build`), it will remove your `.wasp/out/` directory. In there, you may have a `fly.toml` from any prior Fly.io deployments.

While we will improve this process in the future, in the meantime, you have a few options:

1. Copy the `fly.toml` file to a versioned directory, like your Wasp project dir.

From there, you can reference it in `fly deploy --config <path>` commands, like above.

1. Back up the `fly.toml` file somewhere before running `wasp build`, and copy it into .wasp/out/ after.

When the `fly.toml` file exists in the .wasp/out/ dir, you do not need to specify the `--config <path>`.

1. Run `fly config save -a <app-name>` to regenerate the `fly.toml` file from the remote state stored in Fly.io.
