# Packages

TypeScript packages of the Wasp monorepo.
The most important ones are:

- `@wasp/wasp`
  - The package Wasp projects depend on. It pins every other core Wasp package to its own version, which is also the Wasp compiler's version.
- `@wasp/cli`
  - The `wasp` executable wrapper. It also brings `@wasp/deploy` and `@wasp/studio`.
  - `cli/scripts/make-cli-npm-packages` turns it into the published package with the platform-specific binaries as optional dependencies.
- `@wasp/server`, `@wasp/client` and `@wasp/sdk-core`
  - They each encapsulate a part of every Wasp app. See [The peer dependencies of Wasp](#the-peer-dependencies-of-wasp).
- `@wasp/spec`
  - The package that exports the Wasp Spec, which users import in `*.wasp.ts` files as `wasp/spec`.

They are part of the repo's pnpm workspace (`pnpm-workspace.yaml`).

## Build outputs

The Wasp projects in this repo, the examples, are part of the pnpm workspace and depend on `@wasp/wasp` through `workspace:*`.

Projects outside of the workspace, like the ones `wasp-cli new` creates, depend on dev tarballs. `mise run build:dev-packages` builds and packs `@wasp/wasp` and every package it depends on into the gitignored `waspc/.dev-packages/`. The dev `wasp-cli` copies the tarballs from there into the project's root dir, when it creates the project and at the start of every command. So the project's `package.json` and lockfile only have paths inside of the project:

```json
"dependencies": {
  "@wasp/wasp": "file:./.wasp-dev-wasp.tgz"
}
```

The tarballs name each other by relative paths, so the project only lists the ones it depends on directly: `@wasp/wasp`, and `@wasp/test-utils` if it has tests. They sit next to `package.json` because npm reads such a path as relative to the tarball, and pnpm and Bun as relative to the project. Only there do both mean the same.

> [!WARNING]
> After you change a package, run `mise run build:dev-packages`. It builds the packages and refreshes the copies of them that pnpm gives to the Wasp apps in this repo.

### Updating the dev packages of a project outside of the workspace

After you change a package and run `mise run build:dev-packages`, the next dev `wasp-cli` command copies the new tarballs into the project and warns you. The project's lockfile still has the checksums of the old tarballs, so each package manager needs something else to take the new ones:

- npm: `npm update`.
- pnpm: `pnpm install`.
- Bun: delete `bun.lock` and run `bun install`.

### Using the dev Wasp through mise

Run `mise run wasp-cli <args>`. It finds the dev packages by itself.

### Installing the dev Wasp globally

Run `mise run install`, then use `wasp-cli`.

A globally installed `wasp-cli` needs `WASP_DEV_PACKAGES_DIR=<repo>/waspc/.dev-packages` for:

- `wasp-cli new`, so that the new project depends on the dev packages.
- `wasp-cli build`, so that the Docker build gets them.

`mise run install` prints the exact value.

### Creating a new `@wasp/` package

To add a new package:

1. Create a directory in this folder, named like the package without the `@wasp/` scope.
2. Write the package itself.
3. Make sure the package's `package.json` has a `build` script that compiles to `dist/`.
   `mise run build:dev-packages` and `mise run test:packages` run it.

Then add the package to:

- `pnpm-workspace.yaml`.
- The package that brings it:
  - For a CLI command, the `dependencies` of `cli/package.json`.
  - For code that the generated app imports in every app, the `dependencies` of `sdk-core/package.json`, `client/package.json` or `server/package.json`.
  - For code that only some apps need, like `@wasp/test-utils`, the optional `peerDependencies` of `wasp/package.json`. See [The optional peer dependencies of Wasp](#the-optional-peer-dependencies-of-wasp) below.

If `waspc` runs the package:

- Give `@wasp/cli` a run script for it in `cli/src/` (see `run-deploy.ts`).
- Export it from `cli/package.json`.
- Add it to `WaspNpmPackageScript` in `Wasp.Project.WaspNpmPackage`.

### The peer dependencies of Wasp

`@wasp/server`, `@wasp/client` and `@wasp/sdk-core` each list the packages that their part of a Wasp app imports in every app, as `peerDependencies`. `@wasp/wasp` has all three as `peerDependencies` too. That way the package manager installs them next to `@wasp/wasp` and checks their peers against the versions the project lists.

Under pnpm, the generated code in `.wasp/out/` can't see packages that the project doesn't list itself. So Wasp links the three packages and what they bring into `.wasp/out/node_modules` on every compile. See `sdk-core/src/node/sdk/dependencyLinks.ts`.

`@wasp/client` also has the Wasp Vite plugin, which users import as `@wasp/wasp/vite`.

TODO: The three packages still list the packages that only the generated code imports. Move the code that imports them into the three packages, and make the ones only Wasp imports regular dependencies.

When you change a peer dependency:

- `@prisma/client` and `prisma` must have the same version. Also update `waspc/data/Generator/templates/sdk/wasp/prisma-runtime-library.d.ts`.
- `react` and `react-dom` must have the same range.
- `@types/react` and `@types/react-dom` follow React's major version.
- `@types/express` and `@types/express-serve-static-core` must have the same range.
- `@types/node` follows the Node.js major version that Wasp supports.
- Always remember to update the package in ALL `@wasp/` packages that list it.

#### The optional peer dependencies of Wasp

The optional `peerDependencies` of `wasp/package.json` are the packages that only an optional feature needs, like `lucia` for auth. A project lists them itself once its app uses the feature. `waspc` knows which feature needs which package from `Wasp.Generator.OptionalFeature`, and reads the versions from the project's installed `@wasp/wasp`. So keep both in sync (and docs too).

## Packages the generated code imports

There are two ways to add code to the generated Wasp apps:

- by writing Mustache templates in the `waspc/data/Generator/templates` folder
- by working on the packages in this folder that the generated code imports, e.g. `sdk-core/`

Templates are not a real JS project, since they include Mustache syntax. You can't write tests for them or type-check them. The packages are real JS projects, with tests and type checks.

Ideally, most of the logic should be in the packages, and the templates should produce config objects and orchestrate the use of the packages.

### Exports naming convention

The generated server, web app and Wasp SDK all use these packages, so each piece of code is for Node.js, for the browser, or for both.

| Export Path | Node.js | Browser | Description                  |
| ----------- | ------- | ------- | ---------------------------- |
| `.`         | ✅      | ✅      | Code used in both runtimes   |
| `./node`    | ✅      | ❌      | Code used in Node.js runtime |
| `./browser` | ❌      | ✅      | Code used in browser runtime |

A package that holds the code of one side of the app exposes that code at the root export:

- `@wasp/client` is the client app's code.
- `@wasp/server` is the server's code.

Other code in such a package keeps the runtime prefix (e.g. `@wasp/client/node/vite` is the Node.js-only Vite plugin).

## CI builds and release

CI runs the same build scripts, and `waspc/tools/make_binary_package.sh` copies the data files into the release archive. `scripts/pack-published-packages.sh` packs the packages that get published to npm with the same version as the Wasp CLI.
