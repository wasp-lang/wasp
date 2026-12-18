# Wasp Libs

Wasp Libs are Wasp-owned npm packages that contain code that will be used in the
generated Wasp apps. They are building blocks that are used in the generated Wasp
apps.

There are two ways you can add code to the generated Wasp apps:

- by writing Mustache templates in the `waspc/data/Generator/templates` folder
- by working on the libs in this folder

Templates are not a real JS project (they include Mustache syntax) which means you
can't write tests for them, and they can't be type-checked.
The libs, on the other hand, are real JS projects, and you can write tests for them,
and they are type-checked.

Ideally, most of the logic should be in the libs, and the templates should produce
config objects and orchestrate the use of these libs.

## Lib Version

We version the libraries as the current Wasp compiler version e.g. `0.19.2`.
They are considered to be an implementation detail of the Wasp CLI, so their version
is whatever version the Wasp CLI is.

When the Wasp CLI is shipped, the libs are packaged and shipped with it in the
`waspc/data/Generator/libs/` folder, and the Wasp CLI uses these local copies of the libs
when generating the Wasp app.

## Lib Exports Naming Convention

Libs can be used in different contexts:

- Server,
- Web app,
- Wasp SDK.

So each piece of code can be for different runtimes:

- Node.js,
- Browser,
- Neutral (can be used in both runtimes).

Here's the list of possible exports you can have in a lib:

| Export Path | Node.js | Browser | Description                  |
| ----------- | ------- | ------- | ---------------------------- |
| `.`         | ✅      | ✅      | Code used in both runtimes   |
| `./node`    | ✅      | ❌      | Code used in Node.js runtime |
| `./browser` | ❌      | ✅      | Code used in browser runtime |

For example, if you have an `auth` lib that has code that's for both runtimes, browser only code and Node.js only code you would have the following exports in `auth/package.json`:

```json
"exports": {
  ".": {
    "types": "./dist/index.d.ts",
    "default": "./dist/index.js"
  },
  "./node": {
    "types": "./dist/node.d.ts",
    "default": "./dist/node.js"
  },
  "./browser": {
    "types": "./dist/browser.d.ts",
    "default": "./dist/browser.js"
  }
},
```

Which would expose the following import paths:

- `@wasp/lib-auth` (for both runtimes),
- `@wasp/lib-auth/node` (for Node.js only code),
- `@wasp/lib-auth/browser` (for browser-only code).

A lib meant for a single runtime exposes that code at the root export. For example, the browser code of `@wasp/lib-client` is at `@wasp/lib-client`, and the Node.js code of `@wasp/lib-server` is at `@wasp/lib-server`. Such a lib's code for the other runtime keeps the runtime prefix, like `@wasp/lib-client/node/vite`.

## Testing Libs Locally

Wasp Libs are npm libraries you develop in isolation and test them using unit tests.

When you want to test how they integrate with the Wasp CLI and the generated app,
you need to make sure the Wasp CLI can find them.
To do that, you need to pack the compiled libs into the `waspc/data/Generator/libs/` folder, which is
packaged with the Wasp CLI.
Run `mise run build:libs` to compile the libs and pack them into `waspc/data/Generator/libs/`.
Then you can use `mise run wasp-cli` as you normally would.

### `npm` cache busting

`npm` caches the installed packages based on their version. Since we don't change the lib version with each code change, rebuilding the libs and installing them in a Wasp app will install the old cached version.

To bust the cache, use the `bust-libs-cache` command from the root of the Wasp app:

```bash
mise run bust-libs-cache
```

This command removes all `@wasp/lib-*` entries from `package-lock.json`, runs `wasp-cli compile`,
and reinstalls packages. It's faster than deleting the entire `node_modules` directory and removing
the `package-lock.json` file since it only targets Wasp lib packages.

## Adding a New Lib

Create a directory in this folder to contain the new package.

Keep in mind:

- `package.json` should have a `build` script that compiles the package to
  `dist/`. `mise run build:libs` and `mise run test:libs` run it for every lib in
  dependency order, so a lib never has to build itself on install.
- `package.json` should include a `files` field that specifies which files
  should be included e.g. `"files": ["dist"]` if the built files are in `dist/`.

The package will be packaged using `pnpm pack` by the `mise run build:libs` script.

Then tell the Wasp CLI about it:

1. Add the new lib to the `Wasp.Generator.WaspLibs.AvailableLibs` module.
2. Add it to `waspLibsUsedBySdk` (in `Wasp.Generator.SdkGenerator`) and/or
   `waspLibsUsedByServer` (in `Wasp.Generator.ServerGenerator`), matching the
   generated package whose code imports it.

Wasp only copies a lib into the generated app and installs it for the packages
that list it.
