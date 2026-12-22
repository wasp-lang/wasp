# @wasp/lib-devtools

Wasp's panels for [Vite DevTools](https://devtools.vite.dev/), which the Wasp SDK's `wasp()` Vite plugin adds during `wasp dev`. They show up when the project enables Vite DevTools with the `devtools` option in its `vite.config.ts`, which the SDK's `waspDevTools()` config enables for you.

- `waspStudioDevTool()`: runs the `wasp studio` command.
- `prismaStudioDevTool()`: runs the `wasp db studio` command.

## Development

To try a change, run `mise run build:libs` and restart `wasp dev` in a Wasp app (with `mise run bust-libs-cache` if npm keeps the previous build).
