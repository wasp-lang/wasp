---
sidebar_label: From 0.26 to 0.27
---

# Migration from 0.26 to 0.27

## What's new in 0.27?

### Node.js 26

Wasp now requires Node.js 26 or later, the [current LTS line](https://github.com/nodejs/release#release-schedule). It enables the [Temporal API](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Temporal) by default and removes some long-deprecated APIs. Check out Node.js's [release notes](https://nodejs.org/en/blog/release/v26.0.0) for the full list of changes.

### New npm organization

Wasp's npm packages moved from the `@wasp.sh` organization to `@wasp`. The Wasp CLI is now published as `@wasp/cli`, and the Wasp Spec is `@wasp/spec`.

### `wasp dev`

`wasp start` is now called `wasp dev`, like the development command of most other tools. The old command still works, but is deprecated and will be removed in a future version.

`wasp start db` is gone. `wasp dev` and the `wasp db` commands now start the development database for you when needed, and `wasp db start` still starts it on its own.

### Prisma 6

Wasp now uses Prisma 6. Check out Prisma's [upgrade guide](https://www.prisma.io/docs/orm/more/upgrade-guides/upgrading-versions/upgrading-to-prisma-6) for the full list of changes.

### Testing with your own Vitest setup

Wasp no longer installs and runs [Vitest](https://vitest.dev/) for you. You set it up like in any other Vite app, so you choose the versions of Vitest and the testing libraries.

The `wasp/client/test` helpers for rendering components and mocking queries and APIs still work. Read more in the [testing docs](./advanced/testing.md).

### Smaller Docker images

The server's Docker image now contains only the files the server needs at runtime, instead of the whole `node_modules` folder. This makes the image about half the size.

Wasp finds those files by analyzing the server's imports. Some packages load their files in a non-standard way that this analysis can't follow, and you might need to list them in `server.traceDeps`.

The build steps are also ordered so that a code change reuses the installed dependencies, which makes rebuilding the image after a code change faster.

### Error handling

Wasp now handles errors in one consistent way on the server and the client.

The server answers every failed request itself. It sends an `HttpError` you throw as is, and it turns any other error into a generic response that hides the error's details in production.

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

Wasp also requires `@types/node` to match the Node.js major version. Update it in your `package.json`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "devDependencies": {
        // highlight-next-line
        "@types/node": "^24.0.0"
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      "devDependencies": {
        // highlight-next-line
        "@types/node": "^26.0.0"
      }
    }
    ```
  </TabItem>
</Tabs>

Node.js 26 is a new major version with breaking changes. Check out Node.js's [release notes](https://nodejs.org/en/blog/release/v26.0.0) to see if any of them affect your app.

### 2. Switch to the new Wasp CLI package

The Wasp CLI is now published as `@wasp/cli` instead of `@wasp.sh/wasp-cli`. Uninstall the old package first, otherwise npm fails with an `EEXIST` error when installing the new one:

```sh
npm uninstall -g @wasp.sh/wasp-cli
npm i -g @wasp/cli@0.27
```

### 3. Use `wasp dev` instead of `wasp start`

Run your app with `wasp dev` from now on. If you have scripts, READMEs, or AI agent instructions that mention `wasp start`, update them too. `wasp start` keeps working for now, but it prints a deprecation warning.

`wasp start db` no longer exists. You can usually drop it, since `wasp dev` starts the development database for you. If you still want to run the database on its own, use `wasp db start`.

### 4. Rename `@wasp.sh/spec` to `@wasp/spec`

Wasp's packages moved from the `@wasp.sh` npm scope to `@wasp`. Rename the Wasp Spec dependency in your `package.json`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "devDependencies": {
        // highlight-next-line
        "@wasp.sh/spec": "file:.wasp/spec"
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      "devDependencies": {
        // highlight-next-line
        "@wasp/spec": "file:.wasp/spec"
      }
    }
    ```
  </TabItem>
</Tabs>

Then replace `@wasp.sh/spec` with `@wasp/spec` everywhere else in your project. That covers the imports in `main.wasp.ts` and any other `*.wasp.ts` files, and mentions in files like `AGENTS.md` or `CLAUDE.md`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "@wasp.sh/spec";
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "@wasp/spec";
    ```
  </TabItem>
</Tabs>

### 5. Bump the Wasp version

Update the version field in your Wasp config to `^0.27.0`.

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    export default app({
      // highlight-next-line
      wasp: { version: "^0.26.0" },
      // ...
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    export default app({
      // highlight-next-line
      wasp: { version: "^0.27.0" },
      // ...
    });
    ```
  </TabItem>
</Tabs>

Wasp now also requires newer versions of some packages. Update these in your `package.json`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "dependencies": {
        // highlight-next-line
        "react-router": "^8.0.1"
      },
      "devDependencies": {
        // highlight-next-line
        "vite": "^8.1.0"
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      "dependencies": {
        // highlight-next-line
        "react-router": "^8.5.3"
      },
      "devDependencies": {
        // highlight-next-line
        "vite": "^8.4.0"
      }
    }
    ```
  </TabItem>
</Tabs>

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

And run the following command to update the Wasp libraries in your project:

```bash
wasp install
```

### 6. Update your Vitest setup

The `wasp test` command is gone, and Wasp no longer installs testing libraries or configures Vitest for you. The `wasp/client/test` helpers (`renderInContext` and `mockServer`) stay, but they now need `vitest`, `msw`, and `@testing-library/react` in your project's `devDependencies`.

Follow the part that matches your app.

#### If you don't use `wasp test client`

Wasp no longer needs `vitest`, so you can remove it from your project:

1. If your `vite.config.ts` imports `defineConfig` from `vitest/config`, import it from `vite` instead, and remove the `test` section. Otherwise, Vite can't load your config after you remove `vitest`.

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="vite.config.ts"
       // highlight-next-line
       import { defineConfig } from "vitest/config";
       import { wasp } from "wasp/client/vite";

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
       import { wasp } from "wasp/client/vite";

       export default defineConfig({
         plugins: [wasp()],
       });
       ```
     </TabItem>
   </Tabs>

2. Remove `vitest` from your `devDependencies`:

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

1. Install Vitest and the testing libraries your tests use:

   ```bash
   npm install -D vitest jsdom @testing-library/react @testing-library/jest-dom msw
   ```

   Wasp's testing helpers need Vitest 5 and MSW 3, so this also upgrades Vitest if your project is on an older version. If your tests use Vitest features that changed, check [Vitest's migration guide](https://vitest.dev/guide/migration/).

2. Set up Vitest in your `vite.config.ts` with Wasp's `waspTestConfig` helper. It sets the options Wasp used to set for you:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="vite.config.ts"
       import { defineConfig } from "vite";
       import { wasp } from "wasp/client/vite";

       export default defineConfig({
         plugins: [wasp()],
       });
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="vite.config.ts"
       // highlight-next-line
       import { defineConfig } from "vitest/config";
       import { wasp } from "wasp/client/vite";
       // highlight-next-line
       import { waspTestConfig } from "wasp/test";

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

4. Run your tests with Vitest instead of `wasp test client`. Add a `test` script to your `package.json`, or change it if it runs `wasp test client`:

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

   Your tests import the Wasp SDK, so generate it first with `wasp compile`, or keep `wasp dev` running in another terminal:

   ```bash
   wasp compile
   npm test
   ```

Read more in the [testing docs](./advanced/testing.md).

### 7. Upgrade to Prisma 6

Update the Prisma packages in your `package.json`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "dependencies": {
        // highlight-next-line
        "@prisma/client": "5.19.1" // if already present
      },
      "devDependencies": {
        // highlight-next-line
        "prisma": "5.19.1"
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```json title="package.json"
    {
      "dependencies": {
        // highlight-next-line
        "@prisma/client": "6.19.3" // if already present
      },
      "devDependencies": {
        // highlight-next-line
        "prisma": "6.19.3"
      }
    }
    ```
  </TabItem>
</Tabs>

Then run:

```sh
wasp install
wasp db migrate-dev
```

Prisma 6 changed how some things are stored in the database, so `wasp db migrate-dev` creates a new migration if your app needs one. Prisma 6 also has a few breaking changes in Prisma Client. Check [Prisma's upgrade guide](https://www.prisma.io/docs/orm/more/upgrade-guides/upgrading-versions/upgrading-to-prisma-6) to see if any of them affect your app.

### 8. Check relative paths in your server code

The server now runs with your project's root directory as its working directory, instead of `.wasp/out/server`. In the Docker image, that's `/app` instead of `/app/.wasp/out/server`.

If your server code reads or writes files using relative paths, they now resolve from the project root. If you worked around the old behavior (e.g. with paths like `../../../src/data/countries.json`), remove the workaround. If you deploy with Docker and mount a volume at a path inside `/app/.wasp/out/server`, move it to the matching path inside `/app`.

### 9. Check the packages your server loads at runtime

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

### 10. Install the system dependencies your app needs

**If your app doesn't run Python on the server, you can skip this step.**

The generated Dockerfile no longer installs `python3` in the final image, because the Wasp server doesn't use it. If your app runs Python, install it in a [custom Dockerfile](./deployment/methods/overview#customizing-the-dockerfile):

```dockerfile title="Dockerfile"
RUN apk add --no-cache python3
```

### 11. Update your custom Dockerfile

**If you don't have a [`Dockerfile`](./deployment/methods/overview#customizing-the-dockerfile) in your project's dir, you can skip this step.**

The generated Dockerfile changed. Run `wasp dockerfile` to print it with your custom Dockerfile appended at the bottom, and check that your steps still apply to the new stages.

The final stage (`server-production`) no longer contains the `/app/node_modules` folder. It only has the server's bundle and the packages the bundle uses, in `/app/.wasp/out/server`. If your steps use other packages (for example, through `npx`), copy the full `node_modules` from the `server-builder` stage:

```dockerfile title="Dockerfile"
COPY --from=server-builder /app/node_modules /app/node_modules
```

### 12. Import `HttpError` from `wasp/errors`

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

### 13. Update how you read errors on the client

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

### 14. Pass `HttpError` data in the options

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

### 15. Move your error tracking to `onError`

This step is only for apps that send errors to an error tracking service, like Sentry.

Wasp now answers failed requests itself, so an Express error handler you add in `setupFn`, like `Sentry.setupExpressErrorHandler(app)`, no longer receives them. Capture the errors in the new `server.onError` function instead:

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

### 16. Pass raw values as route params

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

### 17. Replace automatic CRUD with Operations {#replace-automatic-crud}

**If you don't use `crud()` in your `main.wasp.ts`, you can skip this step.**

Wasp no longer supports automatic CRUD, so declare each CRUD operation you used as a regular [Query](./features/data/operations/queries.md) or [Action](./features/data/operations/actions.md).

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    import { app, crud } from "@wasp/spec";
    import { createTask } from "./src/tasks" with { type: "ref" };

    export default app({
      // ...
      spec: [
        crud("Tasks", "Task", {
          getAll: {},
          get: {},
          create: { overrideFn: createTask },
          update: {},
          delete: {},
        }),
      ],
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    // highlight-start
    import { action, app, query } from "@wasp/spec";
    import {
      createTask,
      deleteTask,
      getTask,
      getTasks,
      updateTask,
    } from "./src/tasks" with { type: "ref" };
    // highlight-end

    export default app({
      // ...
      spec: [
        // highlight-start
        query(getTasks, { entities: ["Task"] }),
        query(getTask, { entities: ["Task"] }),
        action(createTask, { entities: ["Task"] }),
        action(updateTask, { entities: ["Task"] }),
        action(deleteTask, { entities: ["Task"] }),
        // highlight-end
      ],
    });
    ```
  </TabItem>
</Tabs>

#### Default CRUD implementations

If you used the default implementations, the examples below show each of them for a `Task` entity. Adjust them to your entities, and leave out the `context.user` check in operations you marked with `isPublic`.

<details>
  <summary>Show default CRUD examples</summary>

  ```ts title="src/tasks.ts"
  import type { Prisma } from "@prisma/client";
  import type { Task } from "wasp/entities";
  import { HttpError } from "wasp/errors";
  import type {
    CreateTask,
    DeleteTask,
    GetTask,
    GetTasks,
    UpdateTask,
  } from "wasp/server/operations";

  // getAll
  export const getTasks: GetTasks<void, Task[]> = async (_args, context) => {
    if (!context.user) {
      throw new HttpError(401);
    }
    return context.entities.Task.findMany();
  };

  // get
  export const getTask: GetTask<Pick<Task, "id">, Task | null> = async (
    args,
    context,
  ) => {
    if (!context.user) {
      throw new HttpError(401);
    }
    return context.entities.Task.findUnique({ where: { id: args.id } });
  };

  // create
  export const createTask: CreateTask<Prisma.TaskCreateManyInput, Task> = async (
    args,
    context,
  ) => {
    if (!context.user) {
      throw new HttpError(401);
    }
    return context.entities.Task.create({ data: args });
  };

  // update
  export const updateTask: UpdateTask<
    Pick<Task, "id"> & Prisma.TaskUncheckedUpdateManyInput,
    Task
  > = async (args, context) => {
    if (!context.user) {
      throw new HttpError(401);
    }
    const { id, ...data } = args;
    return context.entities.Task.update({ where: { id }, data });
  };

  // delete
  export const deleteTask: DeleteTask<Pick<Task, "id">, Task> = async (
    args,
    context,
  ) => {
    if (!context.user) {
      throw new HttpError(401);
    }
    return context.entities.Task.delete({ where: { id: args.id } });
  };
  ```
</details>

#### Custom CRUD implementations

If you overrode an operation with `overrideFn`, keep its implementation and change only its type:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/tasks.ts"
    import type { Task } from "wasp/entities";
    import type { Tasks } from "wasp/server/crud";

    type CreateTaskInput = Pick<Task, "description">;

    export const createTask: Tasks.CreateAction<CreateTaskInput, Task> = async (
      args,
      context,
    ) => {
      // ...
    };
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/tasks.ts"
    import type { Task } from "wasp/entities";
    // highlight-next-line
    import type { CreateTask } from "wasp/server/operations";

    type CreateTaskInput = Pick<Task, "description">;

    // highlight-next-line
    export const createTask: CreateTask<CreateTaskInput, Task> = async (
      args,
      context,
    ) => {
      // ...
    };
    ```
  </TabItem>
</Tabs>

#### CRUD on the client

Import the operations from `wasp/client/operations`, use Queries with `useQuery`, and call Actions directly:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```tsx title="src/MainPage.tsx"
    import { Tasks } from "wasp/client/crud";

    const { data: tasks } = Tasks.getAll.useQuery();
    const createTask = Tasks.create.useAction();

    createTask({ description: "Buy milk" });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```tsx title="src/MainPage.tsx"
    // highlight-next-line
    import { createTask, getTasks, useQuery } from "wasp/client/operations";

    // highlight-next-line
    const { data: tasks } = useQuery(getTasks);

    createTask({ description: "Buy milk" });
    ```
  </TabItem>
</Tabs>

### 18. Enjoy your updated Wasp app

That's it!
