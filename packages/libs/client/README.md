# Client Library

App-independent code used by the client of the generated Wasp app.

Entry points:

- `@wasp/lib-client`
- `@wasp/lib-client/node/vite`

The main entry runs in the browser, and in Node.js while Wasp prerenders the client app, so guard any use of browser APIs (e.g. `window`).

See the [Wasp libs conventions](../README.md) for development and packaging.

Builds preserve individual modules and use `.mjs` / `.d.mts` extensions to identify ESM explicitly.
Type export checks run during the build.

The main entry and session module remain side-effectful to preserve cross-tab session synchronization when unused exports are removed. Component CSS is kept only for used components.
