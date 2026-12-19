# The Wasp client

Contains the logic that the client of every Wasp app needs.

This package is a part of [Wasp](https://wasp.sh/) and comes with `@wasp/wasp`, so you don't install it yourself.

- Learn more about Wasp: https://wasp.sh/
- Read the docs: https://wasp.sh/docs
- Join our community: https://discord.gg/rzdnErX

## What's inside

Entry points:

- `@wasp/client`
- `@wasp/client/node/vite`

Read more about the naming convention for exports in the parent [README](../README.md#exports-naming-convention).

The main entry runs in the browser, and in Node.js while Wasp prerenders the client app, so guard any use of browser APIs (e.g. `window`).

`@wasp/client` carries peer dependencies for the client of a Wasp app. Also read more about it in the parent [README](../README.md#the-peer-dependencies-of-wasp).

## Development

See the parent [README](../README.md#packages-the-generated-code-imports) for development and packaging.

The main entry and session module remain side-effectful to preserve cross-tab session synchronization when unused exports are removed. Component CSS is kept only for used components.

> [!NOTE]
> The process of moving client related logic to this package is still ongoing.
