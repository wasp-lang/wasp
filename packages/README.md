# Packages

TypeScript packages of the Wasp monorepo:

- `wasp/` -> `@wasp/wasp`, the package Wasp projects depend on. It pins the other Wasp packages to the same version. Published to npm.
- `cli/` -> `@wasp/cli`, the `wasp` executable wrapper. It brings `@wasp/deploy` and `@wasp/studio`. `cli/scripts/make-cli-npm-packages` turns it into the published package with the platform-specific binaries as optional dependencies.
- `server/`, `client/`, `sdk/` -> `@wasp/server`, `@wasp/client` and `@wasp/sdk`, the packages that the three parts of a Wasp app need. See [below](#the-peer-dependencies-of-wasp). Published to npm.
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
- the `dependencies` of `cli/package.json`. The repo's TS tooling reads the package list from
  there and from `wasp/package.json` (see `waspc/tools/packages/utils.ts`).
- the `overrides` of the example apps

Give `@wasp/cli` a run script for the package in `cli/src/` (see `run-deploy.ts`), export it from
`cli/package.json`, and add it to `WaspNpmPackageScript` in `Wasp.Project.WaspNpmPackage`.

### The peer dependencies of Wasp

`server/`, `client/` and `sdk/` (`@wasp/server`, `@wasp/client` and `@wasp/sdk`) each list the
packages that their part of a Wasp app imports in every app, as `peerDependencies`. `@wasp/wasp`
has all three as `peerDependencies` too. That way npm installs them next to `@wasp/wasp` and
checks their peers against the versions the project lists. As regular dependencies, npm would
install a second copy of a conflicting package under `@wasp/wasp`, without an error.

The generated code is in the project's `.wasp/out/`, outside of `node_modules`, so it has no
dependencies of its own. npm installs these peers into the project, where that code finds them.

TODO: The three packages only list the peer dependencies for now. Move the code that imports
them there, and make the ones only Wasp imports regular dependencies.

When you change a peer dependency:

- `@prisma/client` and `prisma` must have the same version. Also update
  `waspc/data/Generator/templates/sdk/wasp/prisma-runtime-library.d.ts`.
- `react` and `react-dom` must have the same range. Also update `react` in the libs that list it
  (`libs/*/package.json`).
- `@types/react` and `@types/react-dom` follow React's major version. Also update `@types/react`
  in the libs that list it.
- `@types/express` and `@types/express-serve-static-core` must have the same range.
- Add a new one to the package of each part that imports it, with the same range.

## CI builds and release

CI runs the same build scripts, and `waspc/tools/make_binary_package.sh` copies the data files
into the release archive. `scripts/pack-published-packages.sh` packs the packages that get
published to npm with the same version as the Wasp CLI.
