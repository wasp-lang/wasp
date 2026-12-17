# The Wasp SDK core

Contains the API that Wasp's users interact with to build Wasp applications.

This package is a part of [Wasp](https://wasp.sh/) and comes with `@wasp/wasp`, so you don't install it yourself.

- Learn more about Wasp: https://wasp.sh/
- Read the docs: https://wasp.sh/docs
- Join our community: https://discord.gg/rzdnErX

## What's inside

Entry points:

- `@wasp/sdk-core`
- `@wasp/sdk-core/node`
- `@wasp/sdk-core/browser`
- `@wasp/sdk-core/node/vite`

Read more about the naming convention for exports in the parent [README](../README.md#exports-naming-convention).

`@wasp/sdk-core` carries peer dependencies for the Wasp SDK. Also read more about it in the parent [README](../README.md#the-peer-dependencies-of-wasp).

## Development

See the parent [README](../README.md#packages-the-generated-code-imports) for development and packaging.

The browser entry and session module remain side-effectful to preserve cross-tab session synchronization when unused exports are removed. Component CSS is kept only for used components.

> [!NOTE]
> The process of moving SDK related logic to this package is still ongoing.
