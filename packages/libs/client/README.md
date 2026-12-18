# Client Library

App-independent code used by the client of the generated Wasp app.

Entry points:

- `@wasp/lib-client/node/vite`

See the [Wasp libs conventions](../README.md) for development and packaging.

## The Vite plugin

`makeWaspPlugin` makes the Wasp Vite plugin from the data that Wasp generates from the app. `Wasp.Generator.SdkGenerator.Client.VitePluginG` writes that data, so keep it in sync with `src/node/vite/generatedViteConfig.ts`.
