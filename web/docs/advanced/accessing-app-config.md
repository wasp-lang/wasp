---
title: "Accessing the configuration: Wasp config objects"
sidebar_label: Accessing the configuration
description: Read the server config (frontendUrl and serverUrl) and the client config (apiUrl) of a Wasp app, and set their values with WASP_WEB_CLIENT_URL.
---

import { CardLink } from '@site/src/components/CardLink'

# Accessing the configuration

A running Wasp app is a single Node.js process on a single address. It has two parts:

- **The server** - An Express server that implements your app's backend. It also sends the client's files to the browser.

  During development, Wasp runs your server code again when it changes. In production, it runs the code that Wasp bundled when you built your app.

- **The client** - A React app that implements your app's frontend.

  During development, it has hot reloading. In production, it consists of static files with the environment variables embedded during the build.

Check [the introduction](/getting-started/introduction.md) for a more in-depth explanation of Wasp's runtime architecture.

You can configure both parts through environment variables. See [the environment variables page](./env-vars.md) for a full list of supported variables.

Wasp gives you runtime access to the configuration of each part through **configuration objects**.

## Server configuration object

The server configuration object contains these fields, among others:

- `frontendUrl: String` - Set it with env var `WASP_WEB_CLIENT_URL`.

  The URL your users visit, for example, to link to a page in an email.<br />
  Wasp automatically sets it during development when you run `wasp dev`.<br />
  In production, you should set it to your app's public URL.

- `serverUrl: String` - Set it with env var `WASP_SERVER_URL`.

  The URL of your server, for example, to give another service the URL of one of your APIs.<br />
  It has the same address as `frontendUrl`, so you only need to set one of the two env vars.

If you set [`client.baseDir`](./client-customization/client-config.md#base-directory), both URLs include it.

You can access it like this:

```js
import { config } from "wasp/server";

console.log(config.frontendUrl);
```

## Client configuration object

The client configuration object contains this field:

- `apiUrl: String` - Wasp sets it for you.

  The path of your server, for example, to call one of your [APIs](../features/apis.md) without Wasp's `api` helper. The client and the server share the same address, so it's only a path: your [`client.baseDir`](./client-customization/client-config.md#base-directory), or an empty string if you don't set it.

You can access it like this:

```js
import { config } from "wasp/client";

const response = await fetch(`${config.apiUrl}/api/tasks`);
```

### The full URL of your app {#full-url}

To show your users your server's full URL, or to give it to another app, use the `useApiUrl` hook. It returns the address of the page plus your `client.baseDir`:

```jsx
import { useApiUrl } from "wasp/client";

export function ApiDocs() {
  const apiUrl = useApiUrl();
  return <code>curl {apiUrl}/api/tasks</code>;
}
```

Wasp only knows your app's address in the browser. While it [prerenders](./prerendering.md) your pages, and until a page hydrates, `useApiUrl` returns the address in the `WASP_WEB_CLIENT_URL` env var at the time you built your app, or the path if you didn't set it. Once the page hydrates, it switches to the address of the page, without a hydration error. Set `WASP_WEB_CLIENT_URL` when you build your app if the full URL should be in the prerendered HTML, for example for search engines or AI agents that read it.

For the URL of the [MCP server](./mcp.md), use `useMcpServerUrl` from `wasp/client/mcp`, which works the same way.

## API Reference

<CardLink
  to="../api/wasp/server#config"
  kind="api"
  title="config (wasp/server)"
  description="All the fields of the server configuration object."
/>

<CardLink
  to="../api/wasp/client#config"
  kind="api"
  title="config (wasp/client)"
  description="All the fields of the client configuration object."
/>
