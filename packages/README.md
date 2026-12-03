# Packages

TypeScript packages of the Wasp monorepo:

- `wasp/` -> `@wasp/wasp`, the package Wasp projects depend on. It pins `@wasp/cli`, `@wasp/spec`, `@wasp/deploy` and `@wasp/studio` to the same version. Published to npm.
- `cli/` -> `@wasp/cli`, the `wasp` executable wrapper. `cli/scripts/make-cli-npm-packages` turns it into the published package with the platform-specific binaries as optional dependencies.
- `spec/` -> `@wasp/spec`, the package that exports the Wasp Spec, which users import in `main.wasp.ts`. Published to npm.
- `deploy/`, `studio/` -> `@wasp/deploy` and `@wasp/studio`, the implementations of `wasp deploy` and `wasp studio`. Published to npm.
- `libs/` -> Wasp libs, internal npm packages installed into generated apps. See [`libs/README.md`](libs/README.md).
- `wasp-app-runner/` -> CLI for running Wasp apps in e2e tests. Published to npm.

Together with `waspc/tools`, these form the repo's pnpm workspace
(`pnpm-workspace.yaml` at the repo root). Run `pnpm install` at the repo root once; the build scripts
below do it for you.

## Build outputs

`waspc` expects the libs under `waspc/data/Generator/libs/`, and Wasp projects in this repo
depend on the dev tarballs under `waspc/.dev-packages/`. Both are build outputs (gitignored):

- `mise run build:libs` builds each lib and packs it into `waspc/data/Generator/libs/<name>/`.
- `mise run build:dev-packages` builds and packs `spec`, `deploy`, `studio`, `cli` and `wasp`
  into `waspc/.dev-packages/`.

Then use `mise run wasp-cli` as normal, or `mise run install` and then `wasp-cli`. A globally
installed `wasp-cli` needs `WASP_DEV_PACKAGES_DIR=<repo>/waspc/.dev-packages` for `wasp-cli new`,
so that the new project depends on the dev packages, and for `wasp-cli build`, so that the Docker
build gets them. `mise run install` prints the exact value.

### Adding a new package that `waspc` runs

Create a directory in this folder with a `build` script in `package.json` that compiles to
`dist/`. Then add the package to:

- `pnpm-workspace.yaml`
- the `dependencies` of `wasp/package.json`. The repo's TS tooling reads the package list from
  there (see `waspc/tools/packages/utils.ts`).
- the `overrides` of the example apps

Give `@wasp/wasp` a run script for the package in `wasp/scripts/` (see `run-deploy.js`), export
it from `wasp/package.json`, and add it to `WaspNpmPackageScript` in `Wasp.Project.WaspNpmPackage`.

### The peer dependencies of `@wasp/wasp`

Wasp generates the server and the SDK into the project's `.wasp/out/`, not into `node_modules`.
That code has no dependencies of its own, so it finds the packages it imports in the project's
`node_modules`. The `peerDependencies` of `wasp/package.json` are what puts them there: npm
installs the peers of `@wasp/wasp` into the project, and checks the version of any that the
project lists itself.

No other place lists them: `waspc` reads them from the project's installed `@wasp/wasp`.

`peerDependencies` is one flat list, but the packages belong to three parts of an app:

- The server (`waspc/data/Generator/templates/server/`): `cookie-parser`, `cors`, `dotenv`,
  `helmet`, `morgan` and `@types/cors` at runtime. `rollup`, `@rollup/plugin-node-resolve`,
  `rollup-plugin-esbuild` and `nf3` to bundle it.
- The client build (`waspc/data/Generator/templates/sdk/wasp/client/vite/`): `vite`,
  `@vitejs/plugin-react`, `react-dom` and `@types/react-dom`.
- The SDK (the rest of `waspc/data/Generator/templates/sdk/wasp/`, and the libs):
  `@tanstack/react-query`, `ky`, `react-hook-form` and `superjson`.

More than one part uses the rest, and users import most of them in their own code too:

- `express`, `@types/express` and `@types/express-serve-static-core`: the server and the SDK.
- `@prisma/client` and `prisma`: the server, the SDK and the `wasp db` commands.
- `react`, `@types/react` and `react-router`: the client build and the SDK.
- `typescript`: compiles all three.

TODO: Give each part its own package (`@wasp/server`, `@wasp/client`, `@wasp/sdk`) with the code
that imports these packages. Then the ones only Wasp imports become regular dependencies of that
package, and the peers shrink to the ones users share with Wasp.

When you change a peer dependency:

- `@prisma/client` and `prisma` must have the same version. Also update
  `waspc/data/Generator/templates/sdk/wasp/prisma-runtime-library.d.ts`.
- `react` and `react-dom` must have the same range. Also update `react` in the libs that list it
  (`libs/*/package.json`).
- `@types/react` and `@types/react-dom` follow React's major version. Also update `@types/react`
  in the libs that list it.
- `@types/express` and `@types/express-serve-static-core` must have the same range.
- Add a new one to the list of its part above.

## CI builds and release

CI runs the same build scripts, and `waspc/tools/make_binary_package.sh` copies the data files
into the release archive. `scripts/pack-published-packages.sh` packs the packages that get
published to npm with the same version as the Wasp CLI.
