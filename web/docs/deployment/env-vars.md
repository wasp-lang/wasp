---
title: Environment variables for a deployed Wasp app
sidebar_label: Environment variables
description: A deployed Wasp app ignores the .env.client and .env.server files. You pass client env vars when you build your app and set server env vars on your host.
---

# Environment variables

We talked about environment variables in the [environment variables reference](../advanced/env-vars.md). If you haven't read it, make sure to check it out first. In this section, we'll talk about environment variables in the context of deploying the app.

While developing our app on our machine, we had the option of using `.env.client` and `.env.server` files which made it easy to define and manage env vars.

However, when we are deploying our app, **`.env.client` and `.env.server` files will be ignored, and we need to provide env vars differently.**

![Env vars usage in development and production](/img/docs/deployment/env-vars/prod_dev_fade_2.svg)

### Client Env Vars {#client-env-vars}

During the build process, client env vars are injected into the client Javascript code, making them public and readable by anyone. Therefore, you should **never store secrets in them** (such as secret API keys).

When building for production, the `.env.client` file will be ignored, since it is meant to be used only during development.
Instead, you should provide the production client env vars when you build your app.

If you deploy with [`wasp deploy`](./methods/wasp-deploy/overview.md), set them in the command:

```shell
REACT_APP_SOME_VAR_NAME=somevalue wasp deploy fly deploy
```

If you build the Docker image yourself, pass them in the `WASP_CLIENT_ENV` build argument. It takes one variable per line, like a `.env` file:

```shell
docker build .wasp/out --build-arg WASP_CLIENT_ENV="
REACT_APP_SOME_VAR_NAME=somevalue
REACT_APP_SOME_OTHER_VAR_NAME=someothervalue
"
```

You can also keep them in a file, like `.env.client.production`, and pass its contents with `--build-arg WASP_CLIENT_ENV="$(cat .env.client.production)"`. Wasp only uses the variables whose names start with `REACT_APP_`.

If your hosting provider builds the image for you, check how it sets build arguments. On many of them, you can add an env var called `WASP_CLIENT_ENV` with the same contents.

If you [validate your client env vars](../advanced/env-vars.md#custom-env-var-validations), the build fails when one of them is missing.

Also, notice **that setting a single client env var on the server that runs your app has no effect**. Your client code will ignore it, as at that point client code is just static files. To change its value, build your app again.

:::info How it works
What happens behind the scenes is that Wasp will replace all occurrences of `import.meta.env.REACT_APP_SOME_VAR_NAME` in your client code with the env var value you provided. This is done during the build process, so the value is injected into the static files produced from the client code.

Read more about it in [Vite's guide to env variables and modes](https://vite.dev/guide/env-and-mode#env-variables).
:::

### Server Env Vars

When building your Wasp app for production, `.env.server` will be ignored, since it is meant to be used only during development.

You can provide production env vars to your server code in production by defining them and making them available on the server where your server code is running.

::::caution Set the required env vars

Make sure to go through [all the required server env vars](../advanced/env-vars.md#server-general-configuration) like `DATABASE_URL`, `WASP_WEB_CLIENT_URL`, `PORT` etc. and set them up in your production environment.

Even though you don't set these variables in development, they are **required in production** and must be explicitly set. If any of them are missing, your app will fail to start.

**If your app has an [MCP server](../advanced/mcp.md)**, you also need to set [`MCP_SECRET`](../advanced/env-vars.md#mcp-server) to a random string of at least 32 characters. `wasp deploy` sets it when it first sets up your app.

**If you are using the [Wasp CLI](./methods/wasp-deploy/overview.md)** deployment method, Wasp will set the general configuration env vars for you, but you will need to set the rest of the env vars yourself (like the ones for OAuth auth methods or any other custom env vars you might have defined).
::::

#### Your app's address {#app-address}

Set `WASP_WEB_CLIENT_URL` to the address your users visit, like `https://myapp.com`. If you use [`client.baseDir`](../advanced/client-customization/client-config.md#base-directory), include it.

There's also `WASP_SERVER_URL`, which gets the same value if you don't set it. If you set both to different addresses, your app stops when it starts, before it changes your database. This protects you from deploying an app whose client can't find its server.

#### How to set them

Setting server env variables up will highly depend on where you are deploying your app, but in general it comes down to defining the env vars via mechanisms that your hosting provider provides.

For example, if you deploy your app to [Fly](https://fly.io), you can define them using the `fly` CLI tool:

```shell
fly secrets set SOME_VAR_NAME=somevalue
```

We talk about specific providers in the [Cloud Providers section](./methods/cloud-providers.md) or the [self-hosted deployment section](./methods/self-hosted.md).
