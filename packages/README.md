# Packages

TypeScript packages of the Wasp monorepo:

- `wasp/` -> `@wasp/wasp`, the package Wasp projects depend on. It pins every other package here, except `wasp-app-runner`, to its own version, which is the Wasp compiler's version (e.g. `0.27.0`). Published to npm.
- `cli/` -> `@wasp/cli`, the `wasp` executable wrapper. It brings `@wasp/deploy` and `@wasp/studio`. `cli/scripts/make-cli-npm-packages` turns it into the published package with the platform-specific binaries as optional dependencies.
- `server/`, `client/`, `sdk/` -> `@wasp/server`, `@wasp/client` and `@wasp/sdk`, the packages that the three parts of a Wasp app need. `@wasp/wasp` brings the rest of the packages that the generated code imports through them. See [below](#the-peer-dependencies-of-wasp). Published to npm.
- `spec/` -> `@wasp/spec`, the package that exports the Wasp Spec, which users import in `main.wasp.ts` as `wasp/spec`. Published to npm.
- `deploy/`, `studio/` -> `@wasp/deploy` and `@wasp/studio`, the implementations of `wasp deploy` and `wasp studio`. Published to npm.
- `test-utils/` -> `@wasp/test-utils`, the Vitest helpers that a Wasp app with tests installs. Published to npm.
- `wasp-app-runner/` -> CLI for running Wasp apps in e2e tests. Published to npm.
- The rest -> the code that the generated app imports (see [below](#packages-the-generated-code-imports)). Published to npm.

Together with `waspc/tools`, these form the repo's pnpm workspace
(`pnpm-workspace.yaml` at the repo root). Run `pnpm install` at the repo root once; the build scripts
below do it for you.

## Build outputs

The Wasp projects in this repo, the examples, are part of the pnpm workspace and depend on
`@wasp/wasp` through `workspace:*`. Projects outside of the workspace, like the ones `wasp-cli new`
creates, depend on the gitignored dev tarballs under `waspc/.dev-packages/`.
`mise run build:dev-packages` builds and packs `wasp` and every package it depends on into it.

Then use `mise run wasp-cli` as normal, or `mise run install` and then `wasp-cli`. A globally
installed `wasp-cli` needs `WASP_DEV_PACKAGES_DIR=<repo>/waspc/.dev-packages` for `wasp-cli new`,
so that the new project depends on the dev packages, and for `wasp-cli build`, so that the Docker
build gets them. `mise run install` prints the exact value.

After you change a package, run `mise run build`. It builds the packages and runs `pnpm install`,
which refreshes the copies of them that pnpm gives to the Wasp apps in this repo.

### Adding a new package

Create a directory in this folder, named like the package without the `@wasp/` scope. Its
`package.json` needs a `build` script that compiles to `dist/`. `mise run build:dev-packages`
and `mise run test:packages` run it.

Then add the package to:

- `pnpm-workspace.yaml`
- the `dependencies` of the package that brings it: `cli/package.json` for a CLI command, and
  `sdk/package.json`, `client/package.json` or `server/package.json` for code that the generated
  app imports. If only some apps need the package, like `@wasp/test-utils`, add it to the optional
  `peerDependencies` of `wasp/package.json` instead. The repo's TS tooling reads the package list
  from these, starting at `wasp/package.json` (see `waspc/tools/packages/utils.ts`).
- the `overrides` of the example apps

If `waspc` runs the package, give `@wasp/cli` a run script for it in `cli/src/` (see
`run-deploy.ts`), export it from `cli/package.json`, and add it to `WaspNpmPackageScript` in
`Wasp.Project.WaspNpmPackage`.

### The peer dependencies of Wasp

`server/`, `client/` and `sdk/` (`@wasp/server`, `@wasp/client` and `@wasp/sdk`) each list the
packages that their part of a Wasp app imports in every app, as `peerDependencies`. `@wasp/wasp`
has all three as `peerDependencies` too. That way npm installs them next to `@wasp/wasp` and
checks their peers against the versions the project lists. As regular dependencies, npm would
install a second copy of a conflicting package under `@wasp/wasp`, without an error.

The generated code is in the project's `.wasp/out/`, outside of `node_modules`, so it has no
dependencies of its own. npm installs these peers into the project, where that code finds them.

`@wasp/sdk` also has the SDK code that is the same in every app, and brings `@wasp/auth`.
`@wasp/client` also has the Wasp Vite plugin, which users import as `@wasp/wasp/vite`, and
brings `@wasp/vite-ssr`.

TODO: `@wasp/server` only lists dependencies for now, and `@wasp/client` and `@wasp/sdk` still
list the packages that only the generated code imports. Move the code that imports them into
the three packages, and make the ones only Wasp imports regular dependencies.

When you change a peer dependency:

- `@prisma/client` and `prisma` must have the same version. Also update
  `waspc/data/Generator/templates/sdk/wasp/prisma-runtime-library.d.ts`.
- `react` and `react-dom` must have the same range. Also update `react` in the packages that
  list it (e.g. `auth/package.json`).
- `@types/react` and `@types/react-dom` follow React's major version. Also update `@types/react`
  in the packages that list it.
- `@types/express` and `@types/express-serve-static-core` must have the same range.
- `@types/node` follows the Node.js major version that Wasp supports.
- Add a new one to the package of each part that imports it, with the same range.

The optional `peerDependencies` of `wasp/package.json` are the packages that only a certain feature needs,
like `lucia` for auth. A project lists them itself once its app uses the feature. `waspc` knows
which feature needs which package from `Wasp.Generator.OptionalFeatureNpmDeps`, so change both. Keep
the docs in sync too.

## Packages the generated code imports

There are two ways to add code to the generated Wasp apps:

- by writing Mustache templates in the `waspc/data/Generator/templates` folder
- by working on the packages in this folder that the generated code imports, e.g. `sdk/`

Templates are not a real JS project, since they include Mustache syntax. You can't write tests
for them or type-check them. The packages are real JS projects, with tests and type checks.

Ideally, most of the logic should be in the packages, and the templates should produce config
objects and orchestrate the use of the packages.

### Exports naming convention

The generated server, web app and Wasp SDK all use these packages, so each piece of code is for
Node.js, for the browser, or for both.

| Export Path | Node.js | Browser | Description                  |
| ----------- | ------- | ------- | ---------------------------- |
| `.`         | ✅      | ✅      | Code used in both runtimes   |
| `./node`    | ✅      | ❌      | Code used in Node.js runtime |
| `./browser` | ❌      | ✅      | Code used in browser runtime |

## CI builds and release

CI runs the same build scripts, and `waspc/tools/make_binary_package.sh` copies the data files
into the release archive. `scripts/pack-published-packages.sh` packs the packages that get
published to npm with the same version as the Wasp CLI.
