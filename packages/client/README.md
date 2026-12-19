# The Wasp client

Contains the Wasp Vite plugin and the logic that the client of every Wasp app needs.

This package is a part of [Wasp](https://wasp.sh/) and comes with `@wasp/wasp`, so you don't install it yourself. In your `vite.config.ts`, you import the plugin from `@wasp/wasp/vite`, which re-exports it from this package.

- Learn more about Wasp: https://wasp.sh/
- Read the docs: https://wasp.sh/docs
- Read about the Vite config of a Wasp app: https://wasp.sh/docs/advanced/client-customization/custom-vite-config
- Join our community: https://discord.gg/rzdnErX

## What's inside

Entry points:

- `@wasp/client`
- `@wasp/client/node/vite`

Read more about the naming convention for exports in the parent [README](../README.md#exports-naming-convention).

The main entry runs in the browser, and in Node.js while Wasp prerenders the client app, so guard any use of browser APIs (e.g. `window`).

`@wasp/client` also has peer dependencies. They are the npm packages that the client of every Wasp app imports, like `react` and `vite`. Read why in the parent [README](../README.md#the-peer-dependencies-of-wasp).

## Development

The plugin reads the data that Wasp generates from the app. `Wasp.Generator.SdkGenerator.Client.VitePluginG` writes that data, so keep it in sync with `src/node/vite/waspVitePluginConfig.ts`.

See the parent [README](../README.md#packages-the-generated-code-imports) for development and packaging.

The main entry and session module remain side-effectful to preserve cross-tab session synchronization when unused exports are removed. Component CSS is kept only for used components.

> [!NOTE]
> The process of moving client related logic to this package is still ongoing.
