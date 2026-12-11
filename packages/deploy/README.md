# @wasp/deploy

The implementation of the `wasp deploy` command.

This package is a part of [Wasp](https://wasp.sh/) and comes with `@wasp/wasp`, so you don't install it yourself. To use it, run `wasp deploy` in your app.

- Learn more about Wasp: https://wasp.sh/
- Read the docs: https://wasp.sh/docs
- Read about deploying with the Wasp CLI: https://wasp.sh/docs/deployment/methods/wasp-deploy/overview
- Join our community: https://discord.gg/rzdnErX

## Development

To run the deploy package as a standalone TS project, run:

```sh
pnpm install
pnpm run build
node dist/index.js fly ...
```
