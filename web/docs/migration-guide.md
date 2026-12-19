---
sidebar_label: From 0.26 to 0.27
---

import OptionalFeaturesPackages from './_optional-features-packages.md';

# Migration from 0.26 to 0.27

## What's new in 0.27?

### Wasp as a project dependency

Your project now depends on Wasp through the `@wasp/wasp` npm package, which brings the Wasp CLI and the Wasp Spec.

The `@wasp/wasp` version in `package.json` sets the project's Wasp version, so the `wasp: { version }` field in `main.wasp.ts` is gone. Your package manager installs Wasp and the packages it uses with the rest of your dependencies. So the `wasp install` and `wasp deps` commands are gone too, and you use your package manager's commands instead (e.g. `npm install` and `npm ls`).

The global `wasp` command keeps working. Inside a project, it hands each command over to the project's own Wasp.

### Node.js 26

Wasp now requires Node.js 26 or later, the [current LTS line](https://github.com/nodejs/release#release-schedule). It enables the [Temporal API](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Temporal) by default and removes some long-deprecated APIs. Check out Node.js's [release notes](https://nodejs.org/en/blog/release/v26.0.0) for the full list of changes.

### No npm workspaces and no automatic installs

Wasp projects no longer depend on npm workspaces, which also means that Wasp no longer needs to run `npm install` when it compiles your project.

The side effect is that now you need to list the dependencies of the optional Wasp features you are using in your own `package.json` (e.g. `pg-boss` if you are using Wasp jobs). Wasp stops with an error if any of the packages are missing, and names the command you can run to install them.

### `wasp/*` imports without a dependency

Wasp's generated code is no longer a package in your `node_modules`. TypeScript finds your `wasp/...` imports through a tsconfig file that comes with `@wasp/wasp`.

You import the Wasp Spec from `wasp/spec` in `main.wasp.ts`, and the Wasp Vite plugin from `@wasp/wasp/vite` in `vite.config.ts`.

### pnpm and Bun

Wasp now works with pnpm and Bun, next to npm. `wasp new` sets a new project up for the package manager that ran it. Wasp uses your project's package manager in the commands it tells you to run and in the Dockerfile it generates. Read more in [Package managers](./advanced/dependencies.md#package-managers).

### New npm organization

Wasp's npm packages moved from the `@wasp.sh` organization to `@wasp`. The Wasp CLI is now published as `@wasp/cli`.

### `wasp dev`

`wasp start` is now called `wasp dev`, like the development command of most other tools. The old command still works, but is deprecated and will be removed in a future version.

`wasp start db` is gone. `wasp dev` and the `wasp db` commands now start the development database for you when needed, and `wasp db start` still starts it on its own.

### Prisma 6

Wasp now uses Prisma 6. Check out Prisma's [upgrade guide](https://www.prisma.io/docs/guides/upgrade-prisma-orm/v6) for the full list of changes.

### Testing with your own Vitest setup

Wasp no longer installs and runs [Vitest](https://vitest.dev/) for you. You set it up like in any other Vite app, so you choose the versions of Vitest and the testing libraries.

The helpers for rendering components and mocking queries and APIs moved from `wasp/client/test` to the `@wasp/test-utils` package, and work the same. Read more in the [testing docs](./advanced/testing.md).

### Smaller Docker images

The server's Docker image now contains only the files the server needs at runtime, instead of the whole `node_modules` folder. This makes the image about half the size.

Wasp finds those files by analyzing the server's imports. Some packages load their files in a non-standard way that this analysis can't follow, and you might need to list them in `server.traceDeps`.

The build steps are also ordered so that a code change reuses the installed dependencies, which makes rebuilding the image after a code change faster.

### Error handling

Wasp now handles errors in one consistent way on the server and the client.

The server itself answers every failed request, unless a custom error handler you add in `setupFn` answers it first. It sends an `HttpError` you throw as is, and it turns any other error into a generic response that hides the error's details in production.

The server and the client share a single `HttpError` class, which you import from `wasp/errors`. Failed Operations and auth actions throw it on the client, so you check for it the same way on both sides.

Wasp logs every unexpected error in the same format and says where it happened. On the server, that now includes uncaught exceptions and unhandled promise rejections, and an unhandled promise rejection no longer stops the server.

The new `server.onError` and `client.onError` functions receive those unexpected errors, so you can send them to an error tracking service. Read more in the [server config](./advanced/server-customization/server-config.md#handling-unexpected-errors) and [client config](./advanced/client-customization/client-config.md#handling-unexpected-errors) docs.

### No default timeout for Operations

Queries, Actions, and the `api` instance from `wasp/client/api` no longer time out after 10 seconds. This timeout was inadvertently added in Wasp 0.24 and we've now reverted it, so calls will wait for the server's response for as long as the browser allows.

### Automatic CRUD removed

Automatic CRUD generated Queries and Actions for an entity. We introduced it as an early preview in Wasp 0.11, and it stayed in preview for over three years. In that time, we haven't found a case where it was more useful than writing regular [Queries](./features/data/operations/queries.md) and [Actions](./features/data/operations/actions.md), so we decided to remove it.

## How to migrate?

### 1. Upgrade Node.js to 26.13.1 or later {#upgrade-nodejs}

Wasp 0.27 requires Node.js >= 26.13.1 (previously >= 24.22.1). The new Wasp CLI refuses to run on older versions, so upgrade before continuing:

```shell
node -v
# If below 26.13.1, upgrade:
nvm install 26
```

If you deploy with the Dockerfile Wasp generates, your server image moves to `node:26.13.1-alpine3.23` when you rebuild it. If you use a custom Dockerfile, a CI workflow, or a platform that picks its own Node.js version, make sure it runs 26.13.1 or newer.

Node.js 26 is a new major version with breaking changes. Check out Node.js's [release notes](https://nodejs.org/en/blog/release/v26.0.0) to see if any of them affect your app.

### 2. Switch to the new global Wasp CLI package

The global Wasp CLI is now published as `@wasp/cli` instead of `@wasp.sh/wasp-cli`. Uninstall the old package. It doesn't hand commands over to your project's Wasp, so it would keep running Wasp 0.26 on your migrated project:

```sh
npm uninstall -g @wasp.sh/wasp-cli
```

**If you don't want a global Wasp CLI, you can skip the rest of this step.** Your project's `@wasp/wasp` dependency brings the Wasp CLI, and you run it through npm (see [Running Wasp commands](./advanced/cli.md#running-wasp-commands)).

To keep typing `wasp <command>`, install the new package. If you skipped the uninstall above, npm fails here with an `EEXIST` error:

```sh
npm i -g @wasp/cli@0.27
```

### 3. Use `wasp dev` instead of `wasp start`

Run your app with `wasp dev` from now on. If you have scripts, READMEs, or AI agent instructions that mention `wasp start`, update them too. `wasp start` keeps working for now, but it prints a deprecation warning.

`wasp start db` no longer exists. You can usually drop it, since `wasp dev` starts the development database for you. If you still want to run the database on its own, use `wasp db start`.

### 4. Update your `package.json` {#depend-on-wasp}

Make these changes:

- Remove Wasp's two entries from `workspaces`. If it has no other entries, remove the field. Wasp's generated code is no longer a package in `node_modules`. Your `wasp/...` imports keep working, and [step 9](#extend-tsconfig) sets up how TypeScript finds them.
- Replace the `@wasp.sh/spec` devDependency with the `@wasp/wasp` dependency.
- Update:
  - Prisma packages to 6.19.3
  - React Router to 8.5.3
  - Vite to 8.4
  - `@types/node` to 26
- Add `@prisma/client` to `dependencies` if it isn't there, in the same version as `prisma`. Your code can then import it with any package manager.
- Add the npm scripts that new projects come with, for example `npm run dev`. See [Running Wasp commands](./advanced/cli.md#running-wasp-commands) for more details.

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      // highlight-start
      "workspaces": [
        ".wasp/out/*",
        ".wasp/out/sdk/wasp"
      ],
      // highlight-end
      "dependencies": {
        // highlight-start
        "@prisma/client": "5.19.1", // if already present
        "react-router": "^8.0.1"
        // highlight-end
      },
      "devDependencies": {
        // highlight-start
        "@types/node": "^24.0.0",
        "@wasp.sh/spec": "file:.wasp/spec",
        "prisma": "5.19.1",
        "vite": "^8.1.0"
        // highlight-end
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      // highlight-start
      "scripts": {
        "wasp": "wasp",
        "dev": "wasp dev",
        "build": "wasp build",
        "preview": "wasp build start"
      },
      // highlight-end
      "dependencies": {
        // highlight-start
        "@prisma/client": "6.19.3",
        "@wasp/wasp": "0.27.0",
        "react-router": "^8.5.3"
        // highlight-end
      },
      "devDependencies": {
        // highlight-start
        "@types/node": "^26.0.0",
        "prisma": "6.19.3",
        "vite": "^8.4.0"
        // highlight-end
      }
    }
    ```
  </TabItem>
</Tabs>

Prisma 6 has a few breaking changes in Prisma Client. Check [Prisma's upgrade guide](https://www.prisma.io/docs/guides/upgrade-prisma-orm/v6) to see if any of them affect your app.

If your `package.json` lists any of these packages, update them too:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "dependencies": {
        // highlight-start
        "cookie-parser": "~1.4.6",
        "socket.io": "^4.6.1",
        "zod": "^4.3.6"
        // highlight-end
      },
      "devDependencies": {
        // highlight-next-line
        "rollup": "^4.9.6"
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      "dependencies": {
        // highlight-start
        "cookie-parser": "~1.4.7",
        "socket.io": "^4.8.4",
        "zod": "^4.6.7"
        // highlight-end
      },
      "devDependencies": {
        // highlight-next-line
        "rollup": "^4.69.3"
      }
    }
    ```
  </TabItem>
</Tabs>

#### If you have `wasp.overriddenDeps`

Wasp no longer needs the `wasp.overriddenDeps` field.
Override a package with npm's `overrides` field instead, and remove `wasp.overriddenDeps`.

The two fields take different versions. `wasp.overriddenDeps` lists the version Wasp requires, while `overrides` lists the version you want. So don't copy the value over. Set the override to the version from your `dependencies`, since npm fails with `EOVERRIDE` when the two don't match exactly:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "dependencies": {
        "react": "18.2.0",
        "react-dom": "18.2.0"
      },
      // highlight-start
      "wasp": {
        "overriddenDeps": {
          "react": "19.2.1",
          "react-dom": "19.2.1"
        }
      }
      // highlight-end
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      "dependencies": {
        "react": "18.2.0",
        "react-dom": "18.2.0"
      },
      // highlight-start
      "overrides": {
        "react": "18.2.0",
        "react-dom": "18.2.0"
      }
      // highlight-end
    }
    ```
  </TabItem>
</Tabs>

Read more in [Overriding Wasp's dependencies](./advanced/dependencies.md#overriding-wasps-dependencies-advanced).

### 5. Check your `.npmrc`

**If your project has no `.npmrc` file, you can skip this step.**

If your `.npmrc` sets `legacy-peer-deps=true` or `omit=peer`, remove that setting. `@wasp/wasp` brings React, Prisma and the other packages your app needs as peer dependencies, and npm skips peer dependencies with either setting.

If your `.npmrc` sets `min-release-age`, npm won't install packages published in the last 7 days, and that includes a new Wasp release. Exclude Wasp's packages, so you can upgrade on the day a release comes out:

```ini title=".npmrc"
min-release-age=7
# highlight-next-line
min-release-age-exclude[]=@wasp/*
```

### 6. Update your `main.wasp.ts`

You now import the Wasp Spec from `wasp/spec`, so update the imports in your `main.wasp.ts` and any other `*.wasp.ts` files. `@wasp/wasp` in `package.json` now sets the Wasp version, so remove the `wasp` field too:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "@wasp.sh/spec";

    export default app({
      name: "myApp",
      // highlight-next-line
      wasp: { version: "^0.26.0" },
      // ...
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "wasp/spec";

    export default app({
      name: "myApp",
      // ...
    });
    ```
  </TabItem>
</Tabs>

### 7. Replace automatic CRUD with Operations {#replace-automatic-crud}

**If you don't use `crud()` in your `main.wasp.ts`, you can skip this step.**

Wasp no longer supports automatic CRUD, so declare each CRUD operation you used as a regular [Query](./features/data/operations/queries.md) or [Action](./features/data/operations/actions.md). Follow the [Automatic CRUD migration guide](./guides/legacy/crud.md) to migrate away from it.

Until you do, Wasp commands that read your `main.wasp.ts`, like `wasp compile` and `wasp db migrate-dev`, fail with `Module '"wasp/spec"' has no exported member 'crud'`.

### 8. Update your `AGENTS.md`

If your project has an `AGENTS.md` or `CLAUDE.md` from a Wasp starter, replace it with the [`AGENTS.md` of the latest Wasp release](https://raw.githubusercontent.com/wasp-lang/wasp/refs/heads/release/waspc/data/Cli/starters/skeleton/AGENTS.md), so coding agents don't follow outdated instructions. Keep any lines you added yourself.

### 9. Extend the tsconfig that comes with `@wasp/wasp` {#extend-tsconfig}

TypeScript now finds your `wasp/...` imports through a tsconfig file that comes with `@wasp/wasp`. Extend it in `tsconfig.src.json` and in `tsconfig.wasp.json`:

```json title="tsconfig.src.json"
{
  // highlight-next-line
  "extends": "@wasp/wasp/tsconfig.paths.json",
  "compilerOptions": {
    // ...
  }
}
```

```json title="tsconfig.wasp.json"
{
  // highlight-next-line
  "extends": "@wasp/wasp/tsconfig.paths.json",
  "compilerOptions": {
    // ...
  }
}
```

If `tsconfig.src.json` sets its own `compilerOptions.paths`, add Wasp's `wasp/*` entry to them. TypeScript doesn't merge `paths` with the ones of the extended tsconfig, so yours replace Wasp's:

```json title="tsconfig.src.json"
{
  "extends": "@wasp/wasp/tsconfig.paths.json",
  "compilerOptions": {
    "paths": {
      "@/*": ["./src/*"],
      // highlight-next-line
      "wasp/*": ["./.wasp/out/sdk/wasp/dist/*"]
    }
    // ...
  }
}
```

If `tsconfig.wasp.json` sets `compilerOptions.paths`, remove them. Wasp doesn't support custom `paths` in that file.

Your editor can't find the extended file until you install `@wasp/wasp` in [step 11](#reinstall-dependencies).

### 10. Import the Wasp Vite plugin from `@wasp/wasp/vite` {#vite-plugin-import}

The Wasp Vite plugin moved from the generated code into the `@wasp/wasp` package. Update the import in your `vite.config.ts`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="vite.config.ts"
    import { defineConfig } from "vite";
    // highlight-next-line
    import { wasp } from "wasp/client/vite";
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="vite.config.ts"
    import { defineConfig } from "vite";
    // highlight-next-line
    import { wasp } from "@wasp/wasp/vite";
    ```
  </TabItem>
</Tabs>

### 11. Reinstall your dependencies {#reinstall-dependencies}

:::caution Back up your SQLite development database
If your app uses SQLite in development, its database is `.wasp/out/db/dev.db`, so deleting `.wasp` deletes your development data too. Copy the file somewhere outside `.wasp` first if you want to keep it.
:::

Delete the old build output and `node_modules`, and install the dependencies:

```sh
rm -rf .wasp node_modules
npm install
```

### 12. Install the packages of the optional features you use {#optional-features-packages}

Wasp used to install the packages that only some optional features need for you.
Now you install them yourself. Run the command of each optional feature your app uses:

<OptionalFeaturesPackages />

You don't have to get the list right. If a package is missing, Wasp stops with an error that names the package and the command that installs it.

### 13. Migrate your database

Prisma 6 changed how it stores some things in the database, so <InlineWaspCommand command="wasp db migrate-dev" /> creates a new migration if your app needs one:

<WaspCommand command="wasp db migrate-dev" />

Commit the migration, if there is one, and the `package-lock.json`.

### 14. Check relative paths in your server code

The server now runs with your project's root directory as its working directory, instead of `.wasp/out/server`. In the Docker image, that's `/app` instead of `/app/.wasp/out/server`.

If your server code reads or writes files using relative paths, they now resolve from the project root. If you worked around the old behavior (e.g. with paths like `../../../src/data/countries.json`), remove the workaround. If you deploy with Docker and mount a volume at a path inside `/app/.wasp/out/server`, move it to the matching path inside `/app`.

### 15. Check the packages your server loads at runtime

**If you didn't add any npm packages to your app yourself, you can skip this step.** The packages Wasp uses work out of the box.

Otherwise, check if any of the packages your server uses serve or load files from their own folder, like `swagger-ui-express`.

The Docker image now contains only the files Wasp finds by following the server's imports. A package that loads files in a non-standard way misses them in the image. A common case is a package that serves static assets from its own folder (e.g. `swagger-ui-express`), which would fail in production.

List such packages in [`server.traceDeps`](./deployment/methods/overview#missing-files-in-the-docker-image) to copy all of their files:

```ts title="main.wasp.ts"
export default app({
  // ...
  server: {
    traceDeps: ["swagger-ui-dist*"],
  },
})
```

### 16. Install the system dependencies your app needs

**If your server code doesn't run Python or OpenSSL, you can skip this step.**

The generated Dockerfile no longer installs `python3` and `openssl` in the final image, because the Wasp server doesn't use them. If your server code needs them, install them in a [custom Dockerfile](./deployment/methods/overview#customizing-the-dockerfile):

```dockerfile title="Dockerfile"
RUN apk add --no-cache python3 openssl
```

### 17. Update your custom Dockerfile

**If you don't have a [`Dockerfile`](./deployment/methods/overview#customizing-the-dockerfile) in your project's dir, you can skip this step.**

The generated Dockerfile changed. Run <InlineWaspCommand command="wasp dockerfile" /> to print it with your custom Dockerfile appended at the bottom, and check that your steps still apply to the new stages.

The final stage (`server-production`) no longer contains the `/app/node_modules` folder. It only has the server's bundle and the packages the bundle uses, in `/app/.wasp/out/server`. If your steps use other packages (for example, through `npx`), copy the full `node_modules` from the `server-builder` stage:

```dockerfile title="Dockerfile"
COPY --from=server-builder /app/node_modules /app/node_modules
```

### 18. Import `HttpError` from `wasp/errors`

The server and the client now use the same `HttpError` class, so it moved from `wasp/server` to `wasp/errors`. Update your imports:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/queries.ts"
    import { HttpError } from "wasp/server"
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/queries.ts"
    // highlight-next-line
    import { HttpError } from "wasp/errors"
    ```
  </TabItem>
</Tabs>

### 19. Update how you read errors on the client

On the client, failed operations and auth actions now throw an `HttpError`, the same class you throw on the server. It replaces `WaspHttpError` from `wasp/client/api`, and it differs in two ways:

- Its `data` is the `data` you passed on the server. Before, `data` held the whole response body, so you had to read `error.data.data`.
- It is part of the documented public API, so you can rely on checking for it with `instanceof`.

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/SignupPage.tsx"
    try {
      await signup({ username, password })
    } catch (error: any) {
      if (error.statusCode === 422) {
        setErrorMessage(error.data.data.message)
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/SignupPage.tsx"
    // highlight-next-line
    import { HttpError } from "wasp/errors"

    try {
      await signup({ username, password })
    } catch (error: unknown) {
      // highlight-next-line
      if (error instanceof HttpError && error.status === 422) {
        // highlight-next-line
        setErrorMessage(String(error.data?.message))
      }
    }
    ```
  </TabItem>
</Tabs>

### 20. Pass `HttpError` data in the options

`HttpError`'s third argument is now an options object, and the data is one of its options, next to `headers` and `cause`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/queries.ts"
    throw new HttpError(403, "Not allowed", { reason: "NOT_OWNER" })
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/queries.ts"
    throw new HttpError(403, "Not allowed", {
      // highlight-next-line
      data: { reason: "NOT_OWNER" },
    })
    ```
  </TabItem>
</Tabs>

Its status code is also available as `status` now. `statusCode` still works, but it is deprecated.

### 21. Check your custom error handlers

This step is only for apps that add a custom error handler in `setupFn`.

Wasp's error handler now runs after `setupFn`, in place of Express's default one. That means your custom error handler receives every error before Wasp does. Pass the errors you don't want to handle on to Wasp's error handler with `next(error)`.

If you send errors to an error tracking service with a custom error handler, like `Sentry.setupExpressErrorHandler(app)`, it keeps working, but it still only sees failed requests. We recommend the new [`server.onError`](./advanced/server-customization/server-config.md#handling-unexpected-errors) function instead, which also receives the errors that don't come from a request, like the ones from Jobs or the server's startup:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/serverSetup.ts"
    import * as Sentry from "@sentry/node";
    import type { ServerSetupFn } from "wasp/server";

    Sentry.init({ dsn: process.env.SENTRY_SERVER_DSN });

    export const setupServer: ServerSetupFn = async ({ app }) => {
      Sentry.setupExpressErrorHandler(app);
    };
    ```

    ```ts title="main.wasp.ts"
    export default app({
      // ...
      server: {
        setupFn: setupServer,
      },
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/serverSentry.ts"
    import * as Sentry from "@sentry/node";
    // highlight-next-line
    import type { ServerOnErrorFn } from "wasp/server";

    Sentry.init({ dsn: process.env.SENTRY_SERVER_DSN });

    // highlight-start
    export const onServerError: ServerOnErrorFn = (error, context) => {
      Sentry.captureException(error, { tags: { source: context.source } });
    };
    // highlight-end
    ```

    ```ts title="main.wasp.ts"
    export default app({
      // ...
      server: {
        // highlight-next-line
        onError: onServerError,
      },
    });
    ```
  </TabItem>
</Tabs>

On the client, `client.onError` also receives the errors that an error tracker can't see on its own, like an error thrown while rendering a page.

If you use Sentry, follow the updated [Sentry guide](./guides/integrations/sentry.md) for the full setup on both sides.

### 22. Pass raw values as route params

**If you don't use `Link`, `NavLink`, or `routes.<name>.build()` with params, you can skip this step.**

Wasp now keeps params that are `0`, and encodes characters like `/`, `?`, and `#` in route params. If you were encoding them yourself, they might end up encoded twice. From now on, you should pass the raw values instead:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```tsx title="src/TaskList.tsx"
    <Link to="/tasks/:id" params={{ id: encodeURIComponent(task.id) }}>
      {task.title}
    </Link>
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```tsx title="src/TaskList.tsx"
    // highlight-next-line
    <Link to="/tasks/:id" params={{ id: task.id }}>
      {task.title}
    </Link>
    ```
  </TabItem>
</Tabs>

### 23. Switch to pnpm or Bun (optional)

**If you want to stay on npm, you can skip this step.**

Wasp 0.27 also works with pnpm and Bun. To move your project to one of them, follow the steps in [Package managers](./advanced/dependencies.md#package-managers).

### 24. Update your Vitest setup

The `wasp test` command is gone, and Wasp no longer installs testing libraries or configures Vitest for you. The testing helpers (`renderInContext` and `mockServer`) moved from `wasp/client/test` to the `@wasp/test-utils` package, which you now install yourself.

This step comes last because `wasp compile` type-checks your tests together with the rest of your code, so it only passes once the earlier steps are done.

Follow the part that matches your app.

#### If you don't use `wasp test client`

Wasp no longer needs `vitest`, so you can remove it from your project:

1. If your `vite.config.ts` imports `defineConfig` from `vitest/config`, import it from `vite` instead, and remove the `test` section. Otherwise, Vite can't load your config after you remove `vitest`.

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="vite.config.ts"
       // highlight-next-line
       import { defineConfig } from "vitest/config";
       import { wasp } from "@wasp/wasp/vite";

       export default defineConfig({
         plugins: [wasp()],
         // highlight-start
         test: {
           exclude: ["./e2e-tests/**"],
         },
         // highlight-end
       });
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="vite.config.ts"
       // highlight-next-line
       import { defineConfig } from "vite";
       import { wasp } from "@wasp/wasp/vite";

       export default defineConfig({
         plugins: [wasp()],
       });
       ```
     </TabItem>
   </Tabs>

2. Remove `vitest` and any `@vitest/*` packages, like `@vitest/ui`, from your `devDependencies`:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```json title="package.json"
       {
         "devDependencies": {
           // highlight-next-line
           "vitest": "^4.1.9",
           "vite": "^8.4.0"
         }
       }
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```json title="package.json"
       {
         "devDependencies": {
           "vite": "^8.4.0"
         }
       }
       ```
     </TabItem>
   </Tabs>

3. Remove the `vitest/globals` and `@testing-library/jest-dom` references from `src/vite-env.d.ts`, if you have them:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="src/vite-env.d.ts"
       /// <reference types="vite/client" />
       // highlight-start
       /// <reference types="vitest/globals" />
       /// <reference types="@testing-library/jest-dom" />
       // highlight-end
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="src/vite-env.d.ts"
       /// <reference types="vite/client" />
       ```
     </TabItem>
   </Tabs>

#### If you use `wasp test client`

1. Install Vitest, the testing libraries your tests use, and Wasp's testing helpers. If your `package.json` lists any `@vitest/*` packages, like `@vitest/ui`, add them to the command with `@5` (e.g. `@vitest/ui@5`):

   <PackageManagerCommand npm="npm install -D vitest@5 msw@3 jsdom @testing-library/react @testing-library/jest-dom @wasp/test-utils" />

   Wasp's testing helpers need Vitest 5 and MSW 3. The versions in the command make your package manager upgrade them if your project lists older ones. If your tests use Vitest features that changed, check [Vitest's migration guide](https://vitest.dev/guide/migration/).

2. Set up Vitest in your `vite.config.ts` with Wasp's `waspTestConfig` helper. It sets the options Wasp used to set for you:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="vite.config.ts"
       import { defineConfig } from "vite";
       import { wasp } from "@wasp/wasp/vite";

       export default defineConfig({
         plugins: [wasp()],
       });
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="vite.config.ts"
       // highlight-next-line
       import { waspTestConfig } from "@wasp/test-utils/config";
       // highlight-next-line
       import { defineConfig } from "vitest/config";
       import { wasp } from "@wasp/wasp/vite";

       export default defineConfig({
         plugins: [wasp()],
         // highlight-start
         test: waspTestConfig({
           setupFiles: ["./src/test/setup.ts"],
         }),
         // highlight-end
       });
       ```
     </TabItem>
   </Tabs>

   Wasp used to make `test`, `expect`, and the other test functions available globally. If your tests use them without importing them, pass `globals: true` to `waspTestConfig`:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="vite.config.ts"
       test: waspTestConfig({
         setupFiles: ["./src/test/setup.ts"],
       }),
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="vite.config.ts"
       test: waspTestConfig({
         setupFiles: ["./src/test/setup.ts"],
         // highlight-next-line
         globals: true,
       }),
       ```
     </TabItem>
   </Tabs>

   Keep the `vitest/globals` types in `src/vite-env.d.ts`, so TypeScript knows about the globals when Wasp type-checks your tests:

   ```ts title="src/vite-env.d.ts"
   /// <reference types="vite/client" />
   // highlight-next-line
   /// <reference types="vitest/globals" />
   ```

   Or import them from `vitest` in each test file instead:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="src/utils.test.ts"
       import { add } from "./utils";

       test("adds numbers", () => {
         expect(add(1, 2)).toBe(3);
       });
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="src/utils.test.ts"
       // highlight-next-line
       import { expect, test } from "vitest";
       import { add } from "./utils";

       test("adds numbers", () => {
         expect(add(1, 2)).toBe(3);
       });
       ```
     </TabItem>
   </Tabs>


3. Create the setup file you referenced in `setupFiles`. It adds the DOM matchers, like `toBeInTheDocument()`, and removes what a test rendered when the test ends:

   ```ts title="src/test/setup.ts"
   import "@testing-library/jest-dom/vitest";
   import { cleanup } from "@testing-library/react";
   import { afterEach } from "vitest";

   afterEach(() => {
     cleanup();
   });
   ```

   The `import "@testing-library/jest-dom/vitest"` line also adds the types for the DOM matchers, so you can remove the `@testing-library/jest-dom` reference from `src/vite-env.d.ts`:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="src/vite-env.d.ts"
       /// <reference types="vite/client" />
       /// <reference types="vitest/globals" />
       // highlight-next-line
       /// <reference types="@testing-library/jest-dom" />
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="src/vite-env.d.ts"
       /// <reference types="vite/client" />
       /// <reference types="vitest/globals" />
       ```
     </TabItem>
   </Tabs>

4. Import the testing helpers from `@wasp/test-utils` instead of `wasp/client/test`:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="src/TaskList.test.tsx"
       // highlight-next-line
       import { mockServer, renderInContext } from "wasp/client/test";
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="src/TaskList.test.tsx"
       // highlight-next-line
       import { mockServer, renderInContext } from "@wasp/test-utils";
       ```
     </TabItem>
   </Tabs>

5. Run your tests with Vitest instead of `wasp test client`. Add a `test` script to your `package.json`, or change it if it runs `wasp test client`:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```json title="package.json"
       {
         "scripts": {
           // highlight-next-line
           "test": "wasp test client"
         }
       }
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```json title="package.json"
       {
         "scripts": {
           // highlight-next-line
           "test": "vitest"
         }
       }
       ```
     </TabItem>
   </Tabs>

   Your tests import the Wasp SDK, so generate it first with <InlineWaspCommand command="wasp compile" />, or keep <InlineWaspCommand command="wasp dev" /> running in another terminal:

   <WaspCommand>{`
   wasp compile
   npm test
   `}</WaspCommand>

Read more in the [testing docs](./advanced/testing.md).

### 25. Enjoy your updated Wasp app

That's it!
