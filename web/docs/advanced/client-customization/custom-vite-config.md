---
title: "Custom Vite config: plugins and options in Wasp"
sidebar_label: Custom Vite config
description: "Customize vite.config.ts in a Wasp app: add the required wasp() plugin first, then your own plugins and dev server or build options."
---

import { CardLink } from '@site/src/components/CardLink'

# Custom Vite config

Wasp uses [Vite](https://vitejs.dev/) to serve the client during development and bundle it for production. If you want to customize the Vite config, you can do that by editing the `vite.config.{js,ts}` file in your project root directory.

## Required Configuration

You have **full control** over your `vite.config.ts` file. Wasp doesn't manage this file internally. Instead, you must import and use the `wasp()` plugin from `wasp/client/vite` in your Vite configuration. This plugin provides all the essential Wasp features:

- Configuration required for Wasp full-stack apps to work.
- Environment variables validation.
- Prevention of server imports in client code.
- TypeScript type checking during production builds.

Here's the minimal required configuration:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="vite.config.js"
    import { wasp } from "wasp/client/vite";
    import { defineConfig } from "vite";

    export default defineConfig({
      plugins: [wasp()],
    });
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="vite.config.ts"
    import { wasp } from "wasp/client/vite";
    import { defineConfig } from "vite";

    export default defineConfig({
      plugins: [wasp()],
    });
    ```
  </TabItem>
</Tabs>

:::warning Plugin order
The `wasp()` plugin must be the **first** plugin in the `plugins` array. Any other plugins (like Tailwind CSS) should be added after it.
:::

## Enforced Options {#enforced-options}

The `wasp()` plugin enforces certain Vite config values that Wasp needs to function correctly. If you set any of these to a different value in your `vite.config.ts`, Wasp will throw an error asking you to remove them.

| Option | Internal value | Why you can't customize it |
|---|---|---|
| `base` | Based on the [`client.baseDir`](./client-config.md#base-directory) option | Wasp sets the React Router's `basename` to the same value. |
| `envPrefix` | `"REACT_APP_"` | Wasp's environment variable validation depends on this prefix. |
| `build.outDir` | `".wasp/out/web-app/build/"` | Build artifacts must go to the location Wasp expects for deployment. |
| `server.port` | dynamically assigned | Wasp needs to manage the port so it can tell the server and client where to find each other. Use [<InlineWaspCommand command="wasp dev --client-port" />](#custom-dev-server-port) to control it. |
| `server.strictPort` | `true` | Without it, Vite would silently move to another port when the one Wasp gave it is taken, and the server would then point at the wrong URL. |
| `preview.port` | dynamically assigned | Same as `server.port`, but for the preview server that [<InlineWaspCommand command="wasp build start" />](../../deployment/local-testing.md) runs. Use [<InlineWaspCommand command="wasp build start --client-port" />](../cli.md#project-commands) to control it. |

## Customization

You can add additional configuration and plugins as needed. The `wasp()` plugin will use your config and merge it with the built-in defaults.

Vite config customization can be useful for things like:

- Adding additional Vite plugins.
- Customizing the dev server behavior.
- Customizing the build process.

## Plugin Options

The `wasp()` plugin accepts options allowing you to customize the underlying React plugin behavior if needed:

```ts title="vite.config.ts" auto-js
import { wasp } from "wasp/client/vite";
import { defineConfig } from "vite";

export default defineConfig({
  plugins: [
    wasp({
      reactOptions: {
        // Pass any @vitejs/plugin-react options here
      },
    }),
  ],
});
```

## Vite DevTools, Wasp Studio, and Prisma Studio {#vite-devtools}

[Vite DevTools](https://devtools.vite.dev/) add a panel to your app during `wasp dev`. New Wasp projects enable them in the Vite config with `waspDevTools()`. To add it to your app, edit your `vite.config.ts`:

```ts title="vite.config.ts" auto-js
import { wasp, waspDevTools } from 'wasp/client/vite'
import { defineConfig } from 'vite'

export default defineConfig({
  // highlight-next-line
  devtools: waspDevTools(),
  plugins: [wasp()],
})
```

Open them from the floating button at the bottom of the page. The first time, they ask for the auth code that `wasp dev` prints in the terminal. Wasp adds these panels:

- **Wasp Studio**: click **Start Wasp Studio** to see your app as a graph of pages, routes, operations, APIs, jobs, and entities, the same as running <InlineWaspCommand command="wasp studio" />.
- **Prisma Studio**: click **Start Prisma Studio** to browse and edit the data in your database, the same as running <InlineWaspCommand command="wasp db studio" />.

![Wasp Studio open inside an app](/img/docs/advanced/client-customization/custom-vite-config/wasp-devtools.png)

Other Vite plugins might offer their own devtools and panels. You can also use `devtools: true` to get the default Vite panel, without Wasp customizations.

## Examples

Below are some examples of how you can customize the Vite config.

### Changing the Dev Server Behaviour

If you want Vite to open the browser automatically when you run <InlineWaspCommand command="wasp dev" />, you can do that by customizing the `open` option.

```ts title="vite.config.ts" auto-js
import { wasp } from "wasp/client/vite";
import { defineConfig } from "vite";

export default defineConfig({
  plugins: [wasp()],
  server: {
    open: true,
  },
});
```

### Custom Dev Server Port {#custom-dev-server-port}

<InlineWaspCommand command="wasp dev" /> automatically chooses a port for the client dev server. By default, it'll pick the first available port starting from `3000`. If you want to specify a custom port, you can do that with the `--client-port` option.

```shell auto-cli
wasp dev --client-port 4000
```

### Editing from the Chrome DevTools {#devtools-workspace}

Chrome DevTools support [mapping a page's resources to a folder](https://developer.chrome.com/docs/devtools/workspaces), so any changes you make in the browser are reflected back to your files. To enable it, you can use their Vite plugin: [`vite-plugin-devtools-json`](https://github.com/ChromeDevTools/vite-plugin-devtools-json).

1. Install the plugin as a **dev dependency**:

```shell auto-cli
npm i -D vite-plugin-devtools-json
```

2. Extend your `vite.config.{ts,js}`:

```ts title="vite.config.ts" auto-js
import { wasp } from "wasp/client/vite";
import { defineConfig } from "vite";
import devtoolsJson from "vite-plugin-devtools-json";

export default defineConfig({
  plugins: [wasp(), devtoolsJson({ projectRoot: import.meta.dirname })],
});
```

3. Start your app with <InlineWaspCommand command="wasp dev" />, open **Chrome DevTools → Sources → Workspace** and you should see your project automatically mapped. Changes you make in DevTools now save to disk and Vite's HMR updates the browser instantly!

:::tip Path normalisation
The latest version of `vite-plugin-devtools-json` includes Windows, WSL and Docker Desktop path fixes contributed by the Wasp community – make sure you are on version 0.4.0 or greater.
:::

## API Reference

<CardLink
  to="../../api/wasp/client/vite#wasp"
  kind="api"
  title="wasp"
  description="The Wasp Vite plugin and all its options."
/>
