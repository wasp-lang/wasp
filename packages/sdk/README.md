# @wasp/sdk

App-independent code used by the generated Wasp SDK.

This package is a part of [Wasp](https://wasp.sh/) and comes with `@wasp/wasp`, so you don't install it yourself. In your app, you import from `wasp/...`. That is the SDK that Wasp generates for your app, and the SDK imports `@wasp/sdk`.

- Learn more about Wasp: https://wasp.sh/
- Read the docs: https://wasp.sh/docs
- Join our community: https://discord.gg/rzdnErX

## What's inside

Entry points:

- `@wasp/sdk`
- `@wasp/sdk/node`
- `@wasp/sdk/browser`
- `@wasp/sdk/node/vite`

Read more about the naming convention for exports in the parent [README](../README.md#exports-naming-convention).

`@wasp/sdk` also has peer dependencies. They are the npm packages that the Wasp SDK imports in every app. Read why in the parent [README](../README.md#the-peer-dependencies-of-wasp).

## Development

See the parent [README](../README.md#packages-the-generated-code-imports) for development and packaging.

Builds preserve individual modules and use `.mjs` / `.d.mts` extensions to identify ESM explicitly.
Type export checks run during the build.

The browser entry and session module remain side-effectful to preserve cross-tab session synchronization when unused exports are removed. Component CSS is kept only for used components.
