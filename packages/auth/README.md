# Auth Library

This library exports code related to Wasp's auth which is used in the generated Wasp apps' code.

This package is a part of [Wasp](https://wasp.sh/) and comes with `@wasp/wasp`, so you don't install it yourself. In your app, you import auth from `wasp/client/auth` and `wasp/server/auth`.

- Learn more about Wasp: https://wasp.sh/
- Read the docs: https://wasp.sh/docs
- Read about auth in Wasp: https://wasp.sh/docs/features/auth/overview
- Join our community: https://discord.gg/rzdnErX

## What's inside

The library has multiple entry points:

- `index` - used in any runtime (`@wasp/auth`)
- `node` - used in the Node.js runtime (`@wasp/auth/node`)
- `browser` - used in the browser runtime (`@wasp/auth/browser`)

Read more about the naming convention for exports in the parent [README](../README.md#exports-naming-convention).

## Development

Install the dependencies:

```bash
pnpm install
```

Start unit tests in watch mode:

```bash
pnpm run dev
```

Develop code and write unit tests for it.

### Adding a new export

When you need to add a new entry point e.g. `@wasp/auth/web-app`:

1. Add a new entry in `tsdown.config.ts` with the name and entry path.

   ```ts
   createNewEntry({
     name: "web-app", // Name of the file in the dist directory i.e. web-app.js
     entryPath: "./src/web-app/index.ts",
     platform: "browser",
   }),
   ```

2. Add the new entry to `exports` in `package.json`.

   ```json
   "exports": {
     "./web-app": {
       "types": "./dist/web-app.d.ts",
       "import": "./dist/web-app.js"
     }
   }
   ```

## Running tests

We have a few tests that we run to ensure the library is in good shape. You can run them all at once with:

```bash
pnpm run test
```

### Tests coverage

To check the test coverage, run:

```bash
pnpm run test:coverage
```

### Type checking

To type check the code, run:

```bash
pnpm run test:types
```

### Verifying type exports

This test uses [`arethetypeswrong`](https://github.com/arethetypeswrong/arethetypeswrong.github.io) under the hood which:

> attempts to analyze npm package contents for issues with their TypeScript types,
> particularly ESM-related module resolution issues

We use the `--profile esm-only` when running the test because we only care about the ESM related tests since this library will be only imported using ESM.

To test the type exports are okay run:

```bash
pnpm run test:type-exports
```

You want to see `🟢` for all ESM related tests since this library will be only imported using ESM. This means the library's
types will resolve correctly when used in the SDK, the server and the web app.

## Building the library

To build the library, run:

```bash
pnpm run build
```

We are using `tsdown` to build the library which you can configure in `tsdown.config.ts`.
