---
sidebar_label: From 0.26 to 0.27
toc_max_heading_level: 4
---

# Migration from 0.26 to 0.27

This is one of our bigger migration guides. We're picking up the pace now that [Wasp 1.0 is coming](/blog/2026/10/20/wasp-1-0-is-coming), so expect more big changes until we get there.

## What's new in 0.27?

### New npm organization

Wasp's npm packages moved from the `@wasp.sh` organization to `@wasp`. The Wasp CLI is now published as `@wasp/cli`, and the Wasp Spec as `@wasp/spec`.

### Updated Wasp commands

`wasp start` is now called `wasp dev`, like the development command of most other tools. The old command still works but is deprecated and will be removed in a future version.

`wasp dev` and the `wasp db` commands (e.g. `wasp db migrate-dev`) now start the development database for you automatically when needed.
You can still run it manually through `wasp db start`, but the `wasp start db` alias has been removed.

### Testing with your own Vitest setup

Wasp no longer installs and runs Vitest for you. You set it up like in any other Vite app.

The `wasp/client/test` helpers for rendering components and mocking queries and APIs still work.

### Smaller Docker images

The server's Docker image now contains only the files the server needs at runtime, instead of the whole `node_modules` folder. This makes the image about half the size.

Wasp finds those files by analyzing the server's imports. Some packages load their files in a non-standard way that this analysis can't follow, and you might need to list them in `server.traceDeps`.

The build steps are also ordered so that a code change reuses the installed dependencies, which makes rebuilding the image after a code change faster.

### Error handling

Wasp now handles errors in one consistent way on the server and the client. They both share a single `HttpError` class, which you import from `wasp/errors`.

The server itself answers every failed request, unless a custom error handler you add in `setupFn` answers it first. It sends an `HttpError` you throw as is, and it turns any other error into a generic response that hides the error's details in production.

Wasp logs every unexpected error in the same format and says where it happened. The new `server.onError` and `client.onError` functions receive those unexpected errors, so you can send them to an error tracking service. Read more in the [server config](./advanced/server-customization/server-config.md#handling-unexpected-errors) and [client config](./advanced/client-customization/client-config.md#handling-unexpected-errors) docs.

### No default timeout for Operations

Queries, Actions, and the `api` instance from `wasp/client/api` no longer time out after 10 seconds. This timeout was inadvertently added in Wasp 0.24, and we've now reverted it, so calls will wait for the server's response for as long as the browser allows.

### MCP server for agents

Your users can now connect agents like Claude, ChatGPT, or Cursor to their account in your app. You choose which Queries and Actions the agents can use, and Wasp runs the MCP server and the login flow for them. This feature is experimental. Read more in the [MCP server docs](./advanced/mcp.md).

### Server-only Operations

Set `expose: { client: false }` on a Query or an Action to keep it on the server. Wasp then doesn't create an HTTP route for it, so only your server code can call it. Read more in the [Operations docs](./features/data/operations/overview.md#keeping-an-operation-on-the-server).

### Custom password rules

You can replace Wasp's default password rules with your own Zod schema. Read more in the [auth docs](./features/auth/overview.md#custom-password-rules).

### Updated dependencies

Wasp now uses Node.js 26 and Prisma 6, and requires newer versions of Vite, React Router, and a few other packages.

### Automatic CRUD removed

Automatic CRUD generated Queries and Actions for an entity. We introduced it as an early preview in Wasp 0.11, and it stayed in preview for over three years. In that time, we haven't found a case where it was more useful than writing regular Queries and Actions, so we decided to remove it.

## How to migrate?

### Upgrade Wasp

#### 1. Upgrade Node.js to 26.15.1 or later {#upgrade-nodejs}

Wasp 0.27 requires Node.js >= 26.15.1 (previously >= 24.22.1). The new Wasp CLI refuses to run on older versions, so upgrade before continuing:

```shell
node -v
# If below 26.15.1, upgrade:
nvm install 26
```

Node.js 26 is a new major version with breaking changes. Check out Node.js's [release notes](https://nodejs.org/en/blog/release/v26.0.0) to see if any of them affect your app.

#### 2. Switch to the new Wasp CLI package

The Wasp CLI is now published as `@wasp/cli` instead of `@wasp.sh/wasp-cli`:

```sh
npm uninstall -g @wasp.sh/wasp-cli
npm i -g @wasp/cli@0.27
```

#### 3. Update your `package.json`

The Wasp Spec package is now `@wasp/spec`, and Wasp requires newer versions of some packages:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```json title="package.json"
    {
      "dependencies": {
        // highlight-next-line
        "react-router": "^8.0.1"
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
      "dependencies": {
        // highlight-next-line
        "react-router": "^8.5.3"
      },
      "devDependencies": {
        // highlight-start
        "@types/node": "^26.0.0",
        "@wasp/spec": "file:.wasp/spec",
        "prisma": "6.19.3",
        "vite": "^8.4.4"
        // highlight-end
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
        "@prisma/client": "5.19.1",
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
        "@prisma/client": "6.19.3",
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

Then install the packages:

```sh
wasp install
```

#### 4. Update your `main.wasp.ts`

Import from `@wasp/spec`, and set the Wasp version to `^0.27.0`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "@wasp.sh/spec";

    export default app({
      // highlight-next-line
      wasp: { version: "^0.26.0" },
      // ...
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "@wasp/spec";

    export default app({
      // highlight-next-line
      wasp: { version: "^0.27.0" },
      // ...
    });
    ```
  </TabItem>
</Tabs>

Then replace `@wasp.sh/spec` with `@wasp/spec` everywhere else in your project, like in other `*.wasp.ts` files, `AGENTS.md`, or `CLAUDE.md`.

#### 5. Replace automatic CRUD with Operations {#replace-automatic-crud}

> Skip this step if you don't use `crud()` in your `main.wasp.ts`.

Wasp no longer supports automatic CRUD, so declare each CRUD operation you used as a regular [Query](./features/data/operations/queries.md) or [Action](./features/data/operations/actions.md). Follow the [Automatic CRUD migration guide](./guides/legacy/crud.md) to migrate away from it.

#### 6. Migrate your database to Prisma 6

```sh
wasp db migrate-dev
```

Prisma 6 changed how some things are stored in the database, so `wasp db migrate-dev` creates a new migration if your app needs one. Prisma 6 also has a few breaking changes in Prisma Client. Check [Prisma's upgrade guide](https://www.prisma.io/docs/guides/upgrade-prisma-orm/v6) to see if any of them affect your app.

### Update your code

#### 7. Update how you throw `HttpError`

The server and the client now use the same `HttpError` class, so it moved from `wasp/server` to `wasp/errors`.

Additionally, its third argument is now an options object, and `data` is one of its options, next to `headers` and `cause`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/queries.ts"
    import { HttpError } from "wasp/server";

    throw new HttpError(403, "Not allowed", { reason: "NOT_OWNER" });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/queries.ts"
    // highlight-next-line
    import { HttpError } from "wasp/errors";

    throw new HttpError(403, "Not allowed", {
      // highlight-next-line
      data: { reason: "NOT_OWNER" },
    });
    ```
  </TabItem>
</Tabs>

Its status code is also available as `status` now. `statusCode` still works, but it is deprecated.

#### 8. Update how you read errors on the client

On the client, failed operations and auth actions now throw an `HttpError`, the same class you throw on the server. It replaces `WaspHttpError` from `wasp/client/api`, and it differs in two ways:

- Its `data` is the `data` you passed on the server. Before, `data` held the whole response body, so you had to read `error.data.data`.
- It is part of the documented public API, so you can rely on checking for it with `instanceof`.

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/SignupPage.tsx"
    try {
      await signup({ username, password });
    } catch (error: any) {
      if (error.statusCode === 422) {
        setErrorMessage(error.data.data.message);
      }
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/SignupPage.tsx"
    // highlight-next-line
    import { HttpError } from "wasp/errors";

    try {
      await signup({ username, password });
    } catch (error: unknown) {
      // highlight-next-line
      if (error instanceof HttpError && error.status === 422) {
        // highlight-next-line
        setErrorMessage(String(error.data?.message));
      }
    }
    ```
  </TabItem>
</Tabs>

#### 9. Check your custom error handlers in `setupFn`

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

#### 10. Handle logged-out users as `null`

In Operations and APIs, `context.user` was always `null` for logged-out users, but its type wrongly said `AuthUser | undefined`. We corrected the type to `AuthUser | null`. The type of `socket.data.user` in WebSockets now also includes `null`.

Checks like `if (!context.user)` work the same as before. If you pass the user to your own functions, make sure they accept `null`:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/permissions.ts"
    import { type AuthUser } from "wasp/auth";

    // highlight-next-line
    export function isAdmin(user?: AuthUser) {
      return user?.isAdmin ?? false;
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/permissions.ts"
    import { type AuthUser } from "wasp/auth";

    // highlight-next-line
    export function isAdmin(user?: AuthUser | null) {
      return user?.isAdmin ?? false;
    }
    ```
  </TabItem>
</Tabs>

If you have checks like `context.user === undefined`, replace them with `!context.user`.

#### 11. Check your GitHub login settings

Wasp now tells GitHub which callback URL to use, and the login fails if GitHub doesn't return the emails you asked for. In your [GitHub App's settings](https://github.com/settings/apps):

1. Check that the **Callback URL**s include `<your-server-url>/auth/github/callback` for every environment you use the app in.
2. If your GitHub `configFn` requests the `user` or `user:email` scope, go to **Permissions & events** and set **Account permissions** > **Email addresses** to **Read-only**. Existing users have to approve the new permission first, and [their logins can fail until they do](https://docs.github.com/en/apps/maintaining-github-apps/modifying-a-github-app-registration#changing-the-permissions-of-a-github-app). If you don't use the emails, remove the scope instead.

#### 12. Pass raw values as route params

Wasp now keeps params that are `0` and encodes characters like `/`, `?`, and `#` in the params of `Link`, `NavLink`, and `routes.<name>.build()`. If you were encoding them yourself, they might end up encoded twice. From now on, you should pass the raw values instead:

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

#### 13. Check relative paths in your server code

The server now runs with your project's root directory as its working directory, instead of `.wasp/out/server`. In the Docker image, that's `/app` instead of `/app/.wasp/out/server`.

If your server code reads or writes files using relative paths, they now resolve from the project root. If you worked around the old behavior (e.g. with paths like `../../../src/data/countries.json`), remove the workaround. If you deploy with Docker and mount a volume at a path inside `/app/.wasp/out/server`, move it to the matching path inside `/app`.

### Update your tests

Every app needs this step, even if it has no tests, because Wasp used to require `vitest` in your `package.json`.

#### 14. Update your Vitest setup

The `wasp test` command is gone, and Wasp no longer installs testing libraries or configures Vitest for you. The `wasp/client/test` helpers (`renderInContext` and `mockServer`) stay, but they now need `vitest`, `msw`, and `@testing-library/react` in your project's `devDependencies`.

Follow the part that matches your app.

##### If you don't use `wasp test client`

Wasp no longer needs `vitest`, so you can remove it from your project:

1. If your `vite.config.ts` imports `defineConfig` from `vitest/config`, import it from `vite` instead, and remove the `test` section:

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

2. Remove `vitest` and any `@vitest/*` packages, like `@vitest/ui`, from your `devDependencies`:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```json title="package.json"
       {
         "devDependencies": {
           // highlight-next-line
           "vitest": "^4.1.9",
           "vite": "^8.4.4"
         }
       }
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```json title="package.json"
       {
         "devDependencies": {
           "vite": "^8.4.4"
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

##### If you use `wasp test client`

1. Install Vitest and the testing libraries your tests use. If your `package.json` lists any `@vitest/*` packages, like `@vitest/ui`, add them to the command with `@5` (e.g. `@vitest/ui@5`):

   ```bash
   npm install -D vitest@5 msw@3 jsdom @testing-library/react @testing-library/jest-dom
   ```

   Wasp's testing helpers need Vitest 5 and MSW 3. If your tests use Vitest features that changed, check [Vitest's migration guide](https://vitest.dev/guide/migration/).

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

4. Run your tests with Vitest instead of `wasp test client`. Add a `test` script to your `package.json`:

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

   Your tests import the Wasp SDK, so you'll need to generate it first with `wasp compile`, or keep `wasp dev` running in another terminal:

   ```bash
   wasp compile
   npm test
   ```

Read more in the [testing docs](./advanced/testing.md).

### Run your app

#### 15. Use `wasp dev` instead of `wasp start`

Your app should compile now. Run it with `wasp dev` to check that everything works:

```sh
wasp dev
```

If you have scripts, READMEs, or AI agent instructions that mention `wasp start`, update them too. `wasp start` keeps working for now, but it prints a deprecation warning.

`wasp start db` no longer exists. You can usually drop it, since `wasp dev` starts the development database for you. If you still want to run the database on its own, use `wasp db start`.

#### 16. Check your scripts and CI workflows

- Replace `npx prisma db seed` with `wasp db seed`. Running the Prisma command directly was never supported, and it no longer works.
- Pass answers to `wasp new`, `wasp db seed`, and `wasp uninstall` as arguments. They no longer accept piped answers, like `echo my-app | wasp new`, and fail with their `--help` text instead. For example, if you have more than one seed function, run `wasp db seed <seed-name>`.

### Update your deployment

#### 17. Upgrade Node.js where you build and deploy

If you deploy with the Dockerfile Wasp generates, your server image moves from `node:24.22.1-alpine3.23` to `node:26.15.1-alpine3.24` when you rebuild it. If you use a custom Dockerfile, a CI workflow, or a platform that picks its own Node.js version, make sure it runs 26.15.1 or newer.

#### 18. Check the packages your server loads at runtime

The Docker image now contains only the files Wasp finds by following the server's imports. The packages Wasp uses work out of the box, but a package you added yourself can miss files if it loads them in a non-standard way. A common case is a package that serves static assets from its own folder (e.g. `swagger-ui-express`), which would fail in production.

List such packages in [`server.traceDeps`](./deployment/methods/overview#missing-files-in-the-docker-image) to copy all of their files:

```ts title="main.wasp.ts"
export default app({
  // ...
  server: {
    traceDeps: ["swagger-ui-dist*"],
  },
});
```

#### 19. Install Python or OpenSSL if your server code runs them

The generated Dockerfile no longer installs `python3` and `openssl` in the final image, because the Wasp server doesn't use them. If your server code needs them, install them in a [custom Dockerfile](./deployment/methods/overview#customizing-the-dockerfile):

```dockerfile title="Dockerfile"
RUN apk add --no-cache python3 openssl
```

#### 20. Update your custom Dockerfile

The generated Dockerfile changed. Run `wasp dockerfile` to print it with your custom Dockerfile appended at the bottom, and check that your steps still apply to the new stages.

The final stage (`server-production`) no longer contains the `/app/node_modules` folder. It only has the server's bundle and the packages the bundle uses, in `/app/.wasp/out/server`. If your steps use other packages (for example, through `npx`), copy the full `node_modules` from the `server-builder` stage:

```dockerfile title="Dockerfile"
COPY --from=server-builder /app/node_modules /app/node_modules
```

#### 21. Follow the security advisories if you skipped 0.26.2

Wasp 0.27 includes the fixes for two security vulnerabilities from 0.26.2, [GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6) (critical) and [GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5) (high). If you're updating from 0.26.0 or 0.26.1, check in each advisory whether your app was affected.

If it was, updating isn't enough, because it doesn't end sessions or remove login identities that an attacker already created. Once the new version is live in production, follow the rest of the steps in the advisory, together with our guide to [responding to a security incident](./guides/security/responding-to-an-incident.md).

That's it! Enjoy your updated Wasp app.

import OptionalFeaturesPackages from './_optional-features-packages.md';

# Migration from 0.27 to 0.28

## What's new in 0.28?

### Wasp as a project dependency

Your project now depends on Wasp through the `@wasp/wasp` npm package, which brings the Wasp CLI and the Wasp Spec.

The `@wasp/wasp` version in `package.json` sets the project's Wasp version, so the `wasp: { version }` field in `main.wasp.ts` is gone. Your package manager installs Wasp and the packages it uses with the rest of your dependencies. So the `wasp install` and `wasp deps` commands are gone too, and you use your package manager's commands instead (e.g. `npm install` and `npm ls`).

The global `wasp` command keeps working. Inside a project, it hands each command over to the project's own Wasp.

### No npm workspaces and no automatic installs

Wasp projects no longer depend on npm workspaces, which also means that Wasp no longer needs to run `npm install` when it compiles your project.

The side effect is that now you need to list the dependencies of the optional Wasp features you are using in your own `package.json` (e.g. `pg-boss` if you are using Wasp jobs). Wasp stops with an error if any of the packages are missing, and names the command you can run to install them.

### `wasp/*` imports without a dependency

Wasp's generated code is no longer a package in your `node_modules`. TypeScript finds your `wasp/...` imports through a tsconfig file that comes with `@wasp/wasp`.

You import the Wasp Spec from `wasp/spec` in `main.wasp.ts`, and the Wasp Vite plugin from `@wasp/wasp/vite` in `vite.config.ts`.

### pnpm and Bun

Wasp now works with pnpm and Bun, next to npm. `wasp new` sets a new project up for the package manager that ran it. Wasp uses your project's package manager in the commands it tells you to run and in the Dockerfile it generates. Read more in [Package managers](./advanced/dependencies.md#package-managers).

### Testing helpers in their own package

The helpers for rendering components, mocking queries and APIs, and configuring Vitest moved to the `@wasp/test-utils` package, and work the same.

## How to migrate to 0.28?

#### 1. Upgrade the global Wasp CLI

The global Wasp CLI from 0.27 doesn't hand commands over to your project's Wasp, so it would keep running Wasp 0.27 on your migrated project. Upgrade it:

```sh
npm i -g @wasp/cli@0.28
```

If you don't want a global Wasp CLI anymore, uninstall it with `npm uninstall -g @wasp/cli` instead. Your project's `@wasp/wasp` dependency brings the Wasp CLI, and you run it through npm (see [Running Wasp commands](./advanced/cli.md#running-wasp-commands)).

#### 2. Update your `package.json` {#depend-on-wasp}

Make these changes:

- Remove Wasp's two entries from `workspaces`. If it has no other entries, remove the field. Your `wasp/...` imports keep working, and [step 6](#extend-tsconfig) sets up how TypeScript finds them.
- Replace the `@wasp/spec` devDependency with the `@wasp/wasp` dependency.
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
        "react-router": "^8.5.3"
      },
      "devDependencies": {
        // highlight-next-line
        "@wasp/spec": "file:.wasp/spec",
        "prisma": "6.19.3"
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
        "@wasp/wasp": "0.28.0",
        // highlight-end
        "react-router": "^8.5.3"
      },
      "devDependencies": {
        "prisma": "6.19.3"
      }
    }
    ```
  </TabItem>
</Tabs>

##### If you have `wasp.overriddenDeps`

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

#### 3. Check your `.npmrc`

> Skip this step if your project has no `.npmrc` file.

If your `.npmrc` sets `legacy-peer-deps=true` or `omit=peer`, remove that setting. `@wasp/wasp` brings React, Prisma and the other packages your app needs as peer dependencies, and npm skips peer dependencies with either setting.

If your `.npmrc` sets `min-release-age`, npm won't install packages published in the last 7 days, and that includes a new Wasp release. Exclude Wasp's packages, so you can upgrade on the day a release comes out:

```ini title=".npmrc"
min-release-age=7
# highlight-next-line
min-release-age-exclude[]=@wasp/*
```

#### 4. Update your `main.wasp.ts`

Import from `wasp/spec`, and remove the `wasp` field, because `package.json` now sets the Wasp version:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "@wasp/spec";

    export default app({
      // highlight-next-line
      wasp: { version: "^0.27.0" },
      // ...
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    // highlight-next-line
    import { app, page, route } from "wasp/spec";

    export default app({
      // ...
    });
    ```
  </TabItem>
</Tabs>

Then replace `@wasp/spec` with `wasp/spec` in any other `*.wasp.ts` files.

#### 5. Update your `AGENTS.md`

If your project has an `AGENTS.md` or `CLAUDE.md` from a Wasp starter, replace it with the [`AGENTS.md` of the latest Wasp release](https://raw.githubusercontent.com/wasp-lang/wasp/refs/heads/release/waspc/data/Cli/starters/skeleton/AGENTS.md), so coding agents don't follow outdated instructions. Keep any lines you added yourself. In the new file, replace `__waspInstallCommand__` and `__waspCommand__` with your package manager's commands, e.g. `npm install` and `npm run wasp --`.

#### 6. Extend the tsconfig that comes with `@wasp/wasp` {#extend-tsconfig}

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

Your editor can't find the extended file until you install `@wasp/wasp` in [step 8](#reinstall-dependencies).

#### 7. Import the Wasp Vite plugin from `@wasp/wasp/vite` {#vite-plugin-import}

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

#### 8. Reinstall your dependencies {#reinstall-dependencies}

:::caution Back up your SQLite development database
If your app uses SQLite in development, its database is `.wasp/out/db/dev.db`, so deleting `.wasp` deletes your development data too. Copy the file somewhere outside `.wasp` first if you want to keep it.
:::

Delete the old build output and `node_modules`, and install the dependencies:

```sh
rm -rf .wasp node_modules
npm install
```

#### 9. Install the packages of the optional features you use {#optional-features-packages}

Wasp used to install the packages that only some optional features need for you.
Now you install them yourself. Run the command of each optional feature your app uses:

<OptionalFeaturesPackages />

You don't have to get the list right. If a package is missing, Wasp stops with an error that names the package and the command that installs it.

#### 10. Import the testing helpers from `@wasp/test-utils`

> Skip this step if you don't use Wasp's testing helpers.

1. Install the `@wasp/test-utils` package:

   <PackageManagerCommand npm="npm install -D @wasp/test-utils" />

2. Import `waspTestConfig` from `@wasp/test-utils/config` instead of `wasp/test`:

   <Tabs sideBySide>
     <TabItem value="before" label="Before">
       ```ts title="vite.config.ts"
       import { defineConfig } from "vitest/config";
       import { wasp } from "@wasp/wasp/vite";
       // highlight-next-line
       import { waspTestConfig } from "wasp/test";
       ```
     </TabItem>
     <TabItem value="after" label="After">
       ```ts title="vite.config.ts"
       // highlight-next-line
       import { waspTestConfig } from "@wasp/test-utils/config";
       import { defineConfig } from "vitest/config";
       import { wasp } from "@wasp/wasp/vite";
       ```
     </TabItem>
   </Tabs>

3. Import the other testing helpers from `@wasp/test-utils` instead of `wasp/client/test`:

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

#### 11. Check your scripts, CI workflows, and custom Dockerfile

- Replace `wasp install` with `npm install`, or with `npm ci` in CI workflows and deployment scripts.
- Replace `wasp deps` with `npm ls`.
- You can stop installing the Wasp CLI globally in CI workflows. Run your project's own Wasp through its npm scripts instead, for example `npm run build`.
- If you have a custom Dockerfile, run <InlineWaspCommand command="wasp dockerfile" /> to print the generated one with yours appended at the bottom, and check that your steps still apply.

#### 12. Switch to pnpm or Bun (optional)

> Skip this step if you want to stay on npm.

To move your project to pnpm or Bun, follow the steps in [Package managers](./advanced/dependencies.md#package-managers).

That's it! Enjoy your updated Wasp app.
