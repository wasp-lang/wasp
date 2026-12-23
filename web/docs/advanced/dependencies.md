---
title: "Dependencies: npm packages, package managers and overrides in Wasp"
sidebar_label: Dependencies
description: Add npm packages to a Wasp project in package.json, use npm, pnpm, or Bun, install the packages optional Wasp features need, override a version Wasp manages, and change the 7-day minimum release age.
---

import OptionalFeaturesPackages from '../_optional-features-packages.md';

# Dependencies

In a Wasp project, dependencies are defined in a standard way for JavaScript projects: using the [package.json](https://docs.npmjs.com/cli/configuring-npm/package-json) file, located at the root of your project. You can list your dependencies under the `dependencies` or `devDependencies` fields.

### Adding a New Dependency

To add a new package, like `date-fns` (a great date handling library), you use your package manager:

<PackageManagerCommand npm="npm install date-fns" />

This command will add the package in the `dependencies` section of your `package.json` file.

You will notice that `package.json` already lists some packages, like `@wasp/wasp` and `react`. The `@wasp/wasp` version sets your project's Wasp version, so change it only when you upgrade Wasp. Wasp uses the other packages internally, so don't remove them.

### Package managers {#package-managers}

Wasp works with npm, pnpm, and Bun. It doesn't work with Yarn.

When you create a project, <InlineWaspCommand command="wasp new" /> sets it up for the package manager that ran it. For example, `pnpm dlx @wasp/cli@latest new my-app` creates a pnpm project. To choose another one, pass `--package-manager` with `npm`, `pnpm`, or `bun`. The new project names its package manager in the `devEngines.packageManager` field of `package.json`, with the major version you use, so a new major version can't break your installs. Another major version of npm still works, but it prints a warning.

In an existing project, Wasp looks for the package manager in this order:

1. The `packageManager` and `devEngines.packageManager` fields of your `package.json`.
2. The files of a package manager in your project, like `pnpm-workspace.yaml`, `package-lock.json`, `pnpm-lock.yaml`, or `bun.lock`.
3. The same fields and files in the workspace root, if your project is part of a monorepo.
4. The package manager that ran Wasp, e.g. pnpm for `pnpm run dev`.

If none of them say anything, Wasp uses npm. If they name a package manager that Wasp doesn't support, Wasp stops with an error.

Wasp uses your package manager in the commands it tells you to run and in the Dockerfile it generates. Wasp only installs packages when it creates a new project, so you run the install command after you change `package.json` or pull your teammates' changes.

When you build your app, <InlineWaspCommand command="wasp build" /> copies your lockfile into the build, along with your `pnpm-workspace.yaml` or `bunfig.toml`. It also copies the `patches` folder, where `pnpm patch` and `bun patch` save your changes to packages. If you keep patches in another folder, move them there. The Dockerfile that Wasp generates installs your package manager in the version from the `packageManager` or `devEngines.packageManager` field of your `package.json`. If you don't set a version, it uses the npm that comes with Node.js, or the latest pnpm or Bun.

In a monorepo, several projects can share one installed `@prisma/client`. Wasp then generates each project's Prisma client into its own `.wasp/out`, so they don't overwrite each other. If such a project sets its own `paths` in `tsconfig.src.json`, add an entry for it, so TypeScript finds the project's client:

```json title="tsconfig.src.json"
"@prisma/client": ["./.wasp/out/node_modules/@prisma/client"]
```

To move an existing project to another package manager:

1. Delete `node_modules` and the old lockfile.
2. If your `package.json` has a `packageManager` or `devEngines.packageManager` field, change it to the new package manager and its version. Wasp reads these fields first.
3. Move the settings of the old package manager. New npm projects come with an `.npmrc` file and an `allowScripts` field in `package.json`. In pnpm, both go into `pnpm-workspace.yaml`:

   ```yaml title="pnpm-workspace.yaml"
   minimumReleaseAge: 10080
   minimumReleaseAgeExclude:
     - "@wasp/*"
   allowBuilds:
     "@prisma/client": true
     "@prisma/engines": true
     esbuild: true
     fsevents: true
     prisma: true
   strictDepBuilds: false
   ```

   In Bun, the release age goes into [`bunfig.toml`](https://bun.com/docs/runtime/bunfig#install-minimumreleaseage). Bun runs the install scripts that Wasp needs without any settings.

4. Add `@prisma/client` to your `package.json`, in the version of your `prisma` package, if it isn't there yet.
5. Install the packages with the new package manager, and commit its lockfile.

### Using Packages that are Already Used by Wasp Internally

Wasp internally uses certain dependencies (e.g. React, Prisma, Vite, Express) with specific versions. Your project gets them through `@wasp/wasp`, so your package manager installs them.

To import one of them in your own code, add it to your `package.json`, in a version that Wasp accepts. npm also lets you import them without listing them, but pnpm doesn't. With npm, a version that conflicts with Wasp's fails the install with an error that names the version Wasp requires. pnpm warns instead. Run `npm ls <package>`, `pnpm why <package>` or `bun why <package>` to see which version of a package is installed and what requires it.

:::warning
Wasp brings these packages as peer dependencies. With npm, don't set `legacy-peer-deps` or `omit=peer` in your `.npmrc`. With pnpm, keep `autoInstallPeers` on, which is its default.
:::

### Packages that Optional Wasp Features need {#optional-features-packages}

Some optional Wasp features need extra packages. Install them when you start using the feature:

<OptionalFeaturesPackages />

Don't worry, if you forget one, Wasp stops with an error and gives you the command of your package manager that installs the missing packages.

### Overriding Wasp's Dependencies (Advanced)

If you need to use a different version of a Wasp-managed dependency, you can override it. This is an advanced feature intended for:

- Testing newer versions of dependencies before Wasp officially supports them
- Working around bugs in a specific dependency version
- Using older versions for compatibility reasons

:::caution

This functionality is intended to give you control when absolutely necessary, but it comes with risks.

We recommend that you **don't** use override in production projects. We don't test Wasp with different versions of our dependencies, and we don't guarantee functionality or stability. Incompatibilities might be big and obvious, but they can also be subtle and indirect.

When you override dependencies, it's up to you to test your app thoroughly and validate that it works as expected. If issues arise from using overridden versions, it's also up to you to deal with them.

:::


:::tip

If you find the need to override any dependency, we'd appreciate it if you would [post an issue on GitHub](https://github.com/wasp-lang/wasp/issues/new/choose), or a [message on our Discord](https://discord.gg/rzdnErX), explaining your use case. This will make us aware of your needs, and help us prioritize giving you a supported solution faster.

:::

To override a dependency that Wasp uses, use the overrides of your package manager. npm and Bun read the [`overrides`](https://docs.npmjs.com/cli/v11/configuring-npm/package-json#overrides) field of `package.json`, and pnpm reads [`overrides`](https://pnpm.io/settings#overrides) in `pnpm-workspace.yaml`. With npm, if you also list the package in `dependencies`, both must use the exact same version string, or npm fails with `EOVERRIDE`:

<Tabs>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "dependencies": {
        "react": "^19.2.1",
        "react-dom": "^19.2.1"
      }
    }
    ```
  </TabItem>

  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      "dependencies": {
        "react": "19.2.7",
        "react-dom": "19.2.7"
      },
      "overrides": {
        "react": "19.2.7",
        "react-dom": "19.2.7"
      }
    }
    ```
  </TabItem>
</Tabs>

### Supply Chain Protection

New npm projects include an `.npmrc` file with [`min-release-age`](https://docs.npmjs.com/cli/v11/using-npm/config#min-release-age) set to **7 days** by default, and new pnpm projects have the same setting, [`minimumReleaseAge`](https://pnpm.io/settings#minimumreleaseage), in `pnpm-workspace.yaml`. New Bun projects have it as [`minimumReleaseAge`](https://bun.com/docs/runtime/bunfig#install-minimumreleaseage) in `bunfig.toml`. This prevents the package manager from installing any package version that was published less than 7 days ago, which helps protect against [supply chain attacks](https://en.wikipedia.org/wiki/Supply_chain_attack). Malicious packages are typically detected and removed within hours of publication, so by adding a short delay there's a much smaller chance of being targeted by these attacks.

The same file excludes Wasp's own `@wasp/*` packages, so you can upgrade Wasp on the day a release comes out. Keep that setting when you edit the file. Bun only takes exact package names there, so a Wasp release that adds a new `@wasp/*` package needs its name on the list too.

If you need to install a recently published package, adjust the value in your `.npmrc`, `pnpm-workspace.yaml` or `bunfig.toml`. With npm, you can also override it for one command by passing the flag directly:

```sh
npm install some-package --min-release-age=0
```
