# Packages

TypeScript packages of the Wasp monorepo.
The most important ones are:

- `@wasp/wasp`
  - The package Wasp projects depend on. It pins every other core Wasp package to its own version, which is also the Wasp compiler's version.
- `@wasp/cli`
  - The `wasp` executable wrapper. It also brings `@wasp/deploy` and `@wasp/studio`.
  - `cli/scripts/make-cli-npm-packages` turns it into the published package with the platform-specific binaries as optional dependencies.
- `@wasp/server`, `@wasp/client` and `@wasp/sdk-core`
  - They each list the packages that a part of every Wasp app needs. See [The peer dependencies of Wasp](#the-peer-dependencies-of-wasp).
- `@wasp/spec`
  - The package that exports the Wasp Spec, which users import in `*.wasp.ts` files.
- `libs/`
  - The Wasp libs, internal npm packages installed into generated apps. See [`libs/README.md`](libs/README.md).

Together with `waspc/tools`, these form the repo's pnpm workspace (`pnpm-workspace.yaml`).

## Build outputs

`waspc` expects the libs under `waspc/data/Generator/libs/`, and Wasp projects in this repo depend on the dev tarballs from `waspc/.dev-packages/`. Both are gitignored build outputs:

- `mise run build:libs` builds each lib and packs it into `waspc/data/Generator/libs/<name>/`.
- `mise run build:dev-packages` builds and packs `@wasp/wasp` and every package it depends on into `waspc/.dev-packages/`.

A project depends on copies of the tarballs in its own root dir, which git ignores. So its `package.json` and lockfile only have paths inside of the project:

```json
"dependencies": {
  "@wasp/wasp": "file:./.wasp-dev-wasp.tgz"
}
```

The tarballs name each other by relative paths, so the project only lists the `@wasp/wasp` one. `mise run reinstall-dev-wasp-app-deps` copies the tarballs into the project, and so does the dev `wasp-cli`, when it creates a project and at the start of every command.

> [!WARNING]
> After you change a package, a Wasp app in this repo has to install it again. Run `mise run build:dev-packages`, then `mise run reinstall-dev-wasp-app-deps` from the root of the app. It copies the new tarballs into the app and forces `npm` to reinstall them. Plain `npm install` keeps the old ones.

### Using the dev Wasp through mise

Run `mise run wasp-cli <args>`. It finds the dev packages by itself.

### Installing the dev Wasp globally

Run `mise run install`, then use `wasp-cli`.

A globally installed `wasp-cli` needs `WASP_DEV_PACKAGES_DIR=<repo>/waspc/.dev-packages` for:

- `wasp-cli new`, so that the new project depends on the dev packages.
- `wasp-cli build`, so that the Docker build gets them.

`mise run install` prints the exact value.

### Creating a new `@wasp/` package that `waspc` runs

To add a new package:

1. Create a directory in this folder, named like the package without the `@wasp/` scope.
2. Write the package itself.
3. Make sure the package's `package.json` has a `build` script that compiles to `dist/`.

Then add the package to:

- `pnpm-workspace.yaml`.
- The `dependencies` of `cli/package.json`.

So that `waspc` can run it:

- Give `@wasp/cli` a run script for it in `cli/src/` (see `run-deploy.ts`).
- Export it from `cli/package.json`.
- Add it to `WaspNpmPackageScript` in `Wasp.Project.WaspNpmPackage`.

### The peer dependencies of Wasp

`@wasp/server`, `@wasp/client` and `@wasp/sdk-core` each list the packages that their part of a Wasp app imports in every app, as `peerDependencies`. `@wasp/wasp` has all three as `peerDependencies` too. That way the package manager installs them next to `@wasp/wasp` and checks their peers against the versions the project lists.

TODO: The three packages only list the peer dependencies for now. Move the code that imports them there, and make the ones only Wasp imports regular dependencies.

When you change a peer dependency:

- `@prisma/client` and `prisma` must have the same version. Also update `waspc/data/Generator/templates/sdk/wasp/prisma-runtime-library.d.ts`.
- `react` and `react-dom` must have the same range.
- `@types/react` and `@types/react-dom` follow React's major version.
- `@types/express` and `@types/express-serve-static-core` must have the same range.
- Always remember to update the package in ALL `@wasp/` packages and libs that list it.

## CI builds and release

CI runs the same build scripts, and `waspc/tools/make_binary_package.sh` copies the data files into the release archive. `scripts/pack-published-packages.sh` packs the packages that get published to npm with the same version as the Wasp CLI.
