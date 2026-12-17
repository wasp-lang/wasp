# The Wasp SDK

Contains the logic that the SDK of every Wasp app needs.

This package is a part of [Wasp](https://wasp.sh/) and comes with `@wasp/wasp`, so you don't install it yourself.

- Learn more about Wasp: https://wasp.sh/
- Read the docs: https://wasp.sh/docs
- Join our community: https://discord.gg/rzdnErX

## What's inside

Entry points:

- `@wasp/sdk/node/sdk`

Read more about the naming convention for exports in the parent [README](../README.md#exports-naming-convention).

`@wasp/sdk` also has peer dependencies. They are the npm packages that the SDK of every Wasp app imports, like `react` and `prisma`. Read why in the parent [README](../README.md#the-peer-dependencies-of-wasp).

## Development

See the parent [README](../README.md#packages-the-generated-code-imports) for development and packaging.

> [!NOTE]
> The process of moving SDK related logic to this package is still ongoing. Until then, the code is in `@wasp/sdk-core`.
