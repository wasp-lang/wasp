---
sidebar_label: From 0.26 to 0.27
toc_max_heading_level: 4
---

# Migration from 0.26 to 0.27

This is one of our bigger migration guides. We're picking up the pace now that [Wasp 1.0 is coming](/blog/2026/10/20/wasp-1-0-is-coming), so expect more big changes until we get there.

## What's new in 0.27?

### One app on one address {#one-app}

The client and the server now run together, as a single app on a single address. In development, that's `http://localhost:3000`. In production, that's your app's domain.

This makes your app simpler to run and to deploy:

- `wasp dev` runs your whole app on one port, so there's one URL to open, share, or put behind a tunnel.
- `wasp build` generates one Docker image with everything your app needs. You no longer build and host the client separately.
- The client always knows where the server is, so you don't have to configure the server's URL, and your own client doesn't need CORS.

[Nitro](https://nitro.build/) runs the app behind the scenes. You keep writing Operations, APIs, and middleware like before.

### Clean restarts and shutdowns

Your server now finishes the requests and Jobs in progress before it stops, so a new deployment doesn't cut them off. Your `setupFn` can also return a function that cleans up what it started, like timers and connections. Read more in the [server config docs](./advanced/server-customization/server-config.md#cleaning-up).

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

The app's Docker image now contains only the files your app needs at runtime, instead of the whole `node_modules` folder. This makes the image about half the size.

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

Before you start, check if any of these affect you:

- **Wasp 0.26 won't get any more fixes, including security fixes.** Plan to upgrade every app you have in production.
- **Wasp 0.27 doesn't support hosting the client and the server on different addresses.** If that's how you host your app, read [Host the client and the server on one address](#separate-hosting) first.
- **If you deploy with `wasp deploy` and don't have a custom domain, your app's address changes.** The server's address replaces the client's one. Your users have to log in again, and links to the old address stop working, without a redirect. Read [Move an app deployed with `wasp deploy` to one service](#one-service) first, and don't run any `wasp deploy` command with the new version before you've followed it. Otherwise, it can take your app down, or create a new app with an empty database.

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

#### 6. Migrate your database to Prisma 6 {#prisma-6}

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

#### 11. Update the callback URLs of your login providers {#callback-urls}

**If you don't use [social auth](./features/auth/social-auth/overview.md), you can skip this step.**

Login providers now send your users back to your app's address:

| Environment | Before                                             | After                                            |
| ----------- | -------------------------------------------------- | ------------------------------------------------ |
| Development | `http://localhost:3001/auth/<provider>/callback`   | `http://localhost:3000/auth/<provider>/callback` |
| Production  | `https://<server-domain>/auth/<provider>/callback` | `https://<app-domain>/auth/<provider>/callback`  |

The path stays the same. If your app keeps its server's address, like an app [deployed with `wasp deploy`](#one-service) without a custom domain, its production URL doesn't change.

Add the new URLs in the settings of each provider you use. Add the production one before you deploy the new version, and keep the old ones until you're sure you won't go back to the old version. On GitHub, also keep the old production URL first in the list until then, because the old version of your app uses the first one.

If you use Slack, keep your tunnel's address and point the tunnel to port `3000`. If you [wrote your own OAuth login](./guides/integrations/custom-oauth.md) with an `api`, its path stays the same and only the address changes.

If you set [`client.baseDir`](./advanced/client-customization/client-config.md#base-directory), it now goes before `/auth`, for example `https://myapp.com/my-app/auth/google/callback`.

#### 12. Check your GitHub login settings

Wasp now tells GitHub which callback URL to use, and the login fails if GitHub doesn't return the emails you asked for. In your [GitHub App's settings](https://github.com/settings/apps):

1. Check that the **Callback URL**s include `<your-app-url>/auth/github/callback` for every environment you use the app in.
2. If your GitHub `configFn` requests the `user` or `user:email` scope, go to **Permissions & events** and set **Account permissions** > **Email addresses** to **Read-only**. Existing users have to approve the new permission first, and [their logins can fail until they do](https://docs.github.com/en/apps/maintaining-github-apps/modifying-a-github-app-registration#changing-the-permissions-of-a-github-app). If you don't use the emails, remove the scope instead.

#### 13. Pass raw values as route params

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

#### 14. Check relative paths in your server code

The server now runs with your project's root directory as its working directory, instead of `.wasp/out/server`. In the Docker image, that's `/app` instead of `/app/.wasp/out/server`.

If your server code reads or writes files using relative paths, they now resolve from the project root. If you worked around the old behavior (e.g. with paths like `../../../src/data/countries.json`), remove the workaround. If you deploy with Docker and mount a volume at a path inside `/app/.wasp/out/server`, move it to the matching path inside `/app`.

#### 15. Update your server's `setupFn` {#setupfn}

**If you don't use [`server.setupFn`](./advanced/server-customization/server-config.md#setup-function), you can skip this step.**

##### Stop using `server`

`setupFn` no longer receives the Node.js HTTP server, because your app doesn't create its own anymore. TypeScript reports an error if you use `server`. In JavaScript, it's `undefined`.

There's no replacement for it. If you used it to add WebSockets, use [Wasp's WebSocket support](./features/websockets.md) instead. If your app needs the HTTP server for something else, like changing its timeouts, [tell us on Discord](https://discord.gg/rzdnErX). In your [WebSocket function](./features/websockets.md#websocketfn), don't use `io.httpServer` either, since it isn't the server that handles your requests.

##### Clean up what you start

When you change your server code, `wasp dev` now runs it again without stopping the old one first. If your `setupFn` starts something that keeps running, like a timer or a connection, return a function that stops it. Otherwise, you'd have one more of them after each change:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/serverSetup.ts"
    import type { ServerSetupFn } from "wasp/server"

    export const setupServer: ServerSetupFn = async () => {
      setInterval(refreshExchangeRates, 60_000)
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/serverSetup.ts"
    import type { ServerSetupFn } from "wasp/server"

    export const setupServer: ServerSetupFn = async () => {
      // highlight-start
      const timer = setInterval(refreshExchangeRates, 60_000)
      return () => clearInterval(timer)
      // highlight-end
    }
    ```
  </TabItem>
</Tabs>

If your server code starts any of these outside of a function, move them into `setupFn`, because Wasp can't stop them there.

##### Check the middleware you add

Your server now also answers the requests for your pages. The middleware you add with `app.use()` in `setupFn`, or with an [`apiNamespace`](./advanced/server-customization/middleware.md#3-customize-per-path-middleware), runs for the pages under its path too. Make sure it doesn't answer or reject those requests:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/serverSetup.ts"
    import type { ServerSetupFn } from "wasp/server"

    export const setupServer: ServerSetupFn = async ({ app }) => {
      app.use(rejectRequestsWithoutApiKey)
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/serverSetup.ts"
    import type { ServerSetupFn } from "wasp/server"

    export const setupServer: ServerSetupFn = async ({ app }) => {
      // highlight-next-line
      app.use("/external-api", rejectRequestsWithoutApiKey)
    }
    ```
  </TabItem>
</Tabs>

#### 16. Remove `REACT_APP_API_URL` {#remove-api-url}

The client finds the server on its own now, so building your app with `REACT_APP_API_URL` set to any value fails. Remove it from `.env.client`, your CI, your scripts, and your hosting provider's settings.

If your client code reads it, use `config.apiUrl` instead:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/avatar.ts"
    import { env } from "wasp/client"

    export const getAvatarUrl = (userId: string) =>
      `${env.REACT_APP_API_URL}/avatars/${userId}`
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/avatar.ts"
    // highlight-next-line
    import { config } from "wasp/client"

    export const getAvatarUrl = (userId: string) =>
      // highlight-next-line
      `${config.apiUrl}/avatars/${userId}`
    ```
  </TabItem>
</Tabs>

`config.apiUrl` is now a path, like `/my-app`, or an empty string if you don't use `client.baseDir`. Paths work with `fetch` and links, but code that needs a full URL breaks, for example `new URL(config.apiUrl)` throws. Use the [`useApiUrl`](./advanced/accessing-app-config.md#full-url) hook in components instead, or `new URL(config.apiUrl, window.location.origin)` outside of them. In the same way, `mcpServerUrl` from `wasp/client/mcp` is now a path, and `useMcpServerUrl` returns the full URL.

#### 17. Fix the paths that clash {#path-clashes}

Pages, APIs, and files in `public/` now share one address, so two of them can't use the same path. Wasp reports an error when:

- A page or an API uses a path that belongs to Wasp: `/operations`, `/up`, `/socket.io`, `/mcp-app`, or a path under one of them.
- A page or an API has the exact path of one of Wasp's auth routes, like a page at `/auth/me`. Other paths under `/auth`, like a page at `/auth/login`, still work.
- An API that answers `GET` requests hides a page completely.
- Your app has an [MCP server](./advanced/mcp.md), and a page's path is `/mcp`.

Rename the API or the page that the error mentions.

Wasp doesn't check the files in `public/` or the routes you add in `setupFn`, so compare them with your APIs and pages yourself. A file in `public/` wins over an API at the same path. For example, `public/status` hides an API at `GET /status`.

### Update your tests

Every app needs this step, even if it has no tests, because Wasp used to require `vitest` in your `package.json`.

#### 18. Update your Vitest setup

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

#### 19. Use `wasp dev` instead of `wasp start`

Your app should compile now. Run it with `wasp dev` to check that everything works:

```sh
wasp dev
```

If you have scripts, READMEs, or AI agent instructions that mention `wasp start`, update them too. `wasp start` keeps working for now, but it prints a deprecation warning.

`wasp start db` no longer exists. You can usually drop it, since `wasp dev` starts the development database for you. If you still want to run the database on its own, use `wasp db start`.

#### 20. Update everything that connects to your server {#server-address}

Your server now has the same address as your client. Replace `localhost:3001` with `localhost:3000` wherever you use it, such as in tests, scripts, and webhook tunnels. If you use a tunnel, also add its domain to [`server.allowedHosts`](https://vite.dev/config/server-options#server-allowedhosts) in your `vite.config.ts`, because Vite now checks the requests to your server too.

In production, Wasp's routes and your own APIs keep their paths. If your app's address is different from your server's old one, point the mobile apps, scripts, and webhooks that call your server to the new address. If you use a proxy, check that it forwards WebSocket connections on your app's domain.

If you set [`client.baseDir`](./advanced/client-customization/client-config.md#base-directory), it now applies to the server too. Add it to every server URL, including the ones of your own APIs. For example, `/webhook` becomes `/my-app/webhook`.

#### 21. Check your scripts and CI workflows

- Replace `npx prisma db seed` with `wasp db seed`. Running the Prisma command directly was never supported, and it no longer works.
- Pass answers to `wasp new`, `wasp db seed`, and `wasp uninstall` as arguments. They no longer accept piped answers, like `echo my-app | wasp new`, and fail with their `--help` text instead. For example, if you have more than one seed function, run `wasp db seed <seed-name>`.

### Update your deployment

#### 22. Upgrade Node.js where you build and deploy

If you deploy with the Dockerfile Wasp generates, your server image moves from `node:24.22.1-alpine3.23` to `node:26.15.1-alpine3.24` when you rebuild it. If you use a custom Dockerfile, a CI workflow, or a platform that picks its own Node.js version, make sure it runs 26.15.1 or newer.

#### 23. Check the packages your server loads at runtime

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

#### 24. Install Python or OpenSSL if your server code runs them

The generated Dockerfile no longer installs `python3` and `openssl` in the final image, because the Wasp server doesn't use them. If your server code needs them, install them in a [custom Dockerfile](./deployment/methods/overview#customizing-the-dockerfile):

```dockerfile title="Dockerfile"
RUN apk add --no-cache python3 openssl
```

#### 25. Update your custom Dockerfile

The generated Dockerfile changed. Run `wasp dockerfile` to print it with your custom Dockerfile appended at the bottom, and check that your steps still apply to the new stages.

The `server-builder` stage now builds the whole app, and the final stage (`server-production`) no longer contains the `/app/node_modules` folder. It only has your built app and the packages it uses, in `/app/.wasp/out/build`. If your steps use other packages (for example, through `npx`), copy the full `node_modules` from the `server-builder` stage:

```dockerfile title="Dockerfile"
COPY --from=server-builder /app/node_modules /app/node_modules
```

The final stage also runs from `/app` instead of `/app/.wasp/out/server`, and starts the app with `node .wasp/out/server/startProduction.mts` instead of `npm run start-production`. If you define your own `ENTRYPOINT` or `CMD`, update it. If you followed our [connection poolers guide](./guides/deployment/database/connection-poolers.md#with-a-generated-dockerfile), copy the new `ENTRYPOINT` from it.

#### 26. Update how you build your app {#build}

**If you deploy with `wasp deploy` and don't build your app in any other way, you can skip this step.**

The Docker image that `wasp build` generates now contains the whole app, so you don't need to build and host the client separately. Check your scripts, CI workflows, and Dockerfile for these:

- **Client env vars:** Pass them to the Docker build, in the `WASP_CLIENT_ENV` build argument. It takes the contents of an `.env` file:

  ```shell
  docker build .wasp/out --build-arg WASP_CLIENT_ENV="$(cat .env.client.production)"
  ```

- **Building without Docker:** `npx vite build` now builds the whole app instead of only the client. Start it with `node .wasp/out/server/startProduction.mts`, which also applies the database migrations. The `bundle` and `start-production` npm scripts are gone.
- **Paths of the built files:** They changed as follows:

  | Before                        | After                      |
  | ----------------------------- | -------------------------- |
  | `.wasp/out/web-app/build`     | `.wasp/out/build/public`   |
  | `.wasp/out/server/bundle`     | `.wasp/out/build/server`   |
  | `/assets/*` (in the browser)  | `/_wasp/*`                 |

- **Time to stop:** Give your app 30 seconds to stop, so it can finish the requests and Jobs in progress. In Docker, that's `docker stop -t 30`.

The [cloud provider](./deployment/methods/cloud-providers.md) and [self-hosted](./deployment/methods/self-hosted.md) guides show the new setup for each host.

#### 27. Check the HTML your app serves {#html}

- **HTML uploaded by your users:** If your server sends HTML or SVG files that your users uploaded, send them as downloads (with the `Content-Disposition: attachment` header) or serve them from another domain. On your app's address, a script in them can read your users' login sessions.
- **`head` in your app spec:** Wasp now adds its contents to the page as is. If you relied on Vite to process them in production, for example to replace `%REACT_APP_SOME_VAR%` or to bundle a `<script type="module" src="/src/...">`, move that code into your client code, for example its [`setupFn`](./advanced/client-customization/client-config.md#setup-function). The same goes for Vite plugins that use `transformIndexHtml`.

#### 28. Host the client and the server on one address {#separate-hosting}

**If you deploy with `wasp deploy`, skip this step and follow [Move an app deployed with `wasp deploy` to one service](#one-service) instead.**

Wasp 0.27 doesn't support hosting the client and the server on different addresses, like `myapp.com` and `api.myapp.com`, or the client on a static host like Netlify or Cloudflare. If you host your app like that, you have two options:

- **Move to one address.** Deploy the app's Docker image to where your server runs now, and point the client's domain to it. Then remove the static host.
- **Stay on Wasp 0.26.** Keep in mind that it doesn't get any more fixes, including security fixes.

Wasp's server can't run on Netlify or Cloudflare Workers yet. If your client is on one of them, you need another host for the whole app for now, like the ones in our [deployment guides](./deployment/methods/cloud-providers.md#guides). You can keep Cloudflare in front of it as a CDN.

To move to one address:

1. Set `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL` to the address your users visit. If you set `client.baseDir`, include it in both.
2. Remove `REACT_APP_API_URL`, as described in [Remove `REACT_APP_API_URL`](#remove-api-url).
3. If you set `deployment.mode` in your `main.wasp.ts`, remove it.
4. Deploy the new version, and check that it works on your server's address.
5. Point your client's domain to your server.
6. Once you're sure you won't go back, remove the static host and the old callback URLs.

To keep you from deploying a client that can't find its server, Wasp stops with an error if any of the first three is missing. The first one is checked when the app starts in production, before it applies the database migrations.

:::caution
Compare `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL` before you deploy. If they point to different addresses, the new version doesn't start. Unless your host keeps the old version running until the new one works, your app is down until you fix them.
:::

Browser tabs that are open during the switch keep the old client, which can't reach the new server until your users reload the page.

#### 29. Follow the security advisories if you skipped 0.26.2

Wasp 0.27 includes the fixes for two security vulnerabilities from 0.26.2, [GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6) (critical) and [GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5) (high). If you're updating from 0.26.0 or 0.26.1, check in each advisory whether your app was affected.

If it was, updating isn't enough, because it doesn't end sessions or remove login identities that an attacker already created. Once the new version is live in production, follow the rest of the steps in the advisory, together with our guide to [responding to a security incident](./guides/security/responding-to-an-incident.md).

That's it! Enjoy your updated Wasp app.

## Move an app deployed with `wasp deploy` to one service {#one-service}

`wasp deploy` used to create one service for the client and another for the server. It now deploys the whole app as one service. This is a breaking change that `wasp deploy` doesn't detect, so move your app with this guide before you run any `wasp deploy` command with the new version.

Moving to one service is a manual process. You keep the server's service, with its database, its secrets, and its address, and it takes over the client's domain. The client's service goes away at the end. After that, `wasp deploy` works like before.

In this guide, `<name>` is the name you deployed your app with, so your services are called `<name>-client` and `<name>-server`.

### What to expect

- **Your app is down for a while**, from the moment you deploy the new version until your domain points to it. DNS changes and certificates decide how long that takes, so pick a quiet moment.
- **Without a custom domain, your app gets a new address**, the one your server has now. Your users have to log in again, and there's no redirect from the old address. Until you stop the client's service, the old address keeps showing your old client, which can no longer reach your server. After that, the old address stops answering.
- **With a custom domain, your users stay logged in**, as long as the domain and `JWT_SECRET` don't change.
- **Webhooks and mobile apps** that call the server's address keep working, unless you use `client.baseDir`.

:::danger Never delete the database
On Fly, the database is a separate app called `<name>-db`. On Railway, it's part of the project, so never delete the project. You can only restore Railway's own backups inside the same project and environment.
:::

:::warning What happens if you run `wasp deploy` first
- `wasp deploy fly deploy` stops and says that `fly-app.toml` is missing, and suggests running `wasp deploy fly setup`. Don't: follow this guide instead.
- `wasp deploy fly setup` and `wasp deploy fly launch` stop if you use your app's current name. With any other name, they create a new app with a new and empty database, new secrets, and a new address. If both servers used the same database, both would run your Jobs.
- `wasp deploy railway deploy` deploys the new version to `<name>-server` right away. Its URLs still point to two addresses, so it doesn't start. Your existing service has no health check, so Railway replaces the old version anyway, and your app is down until you set the URLs as described below. `wasp deploy` still reports success.
- `wasp deploy railway setup` and `wasp deploy railway launch` keep `<name>-server` and its variables. If your database service isn't called `Postgres`, they add a new and empty one, which your app doesn't use. `launch` then deploys like `wasp deploy railway deploy`.
:::

### Before you deploy

1. **Deploy your app one last time with Wasp 0.26**, if you have changes that aren't live yet. This also applies their database migrations.

2. **Upgrade your code** by following the steps above. Make sure `migrations/` has no new files. The new version applies migrations before it starts, so a failed deployment could still change your database, and you couldn't go back.

   If the upgrade created a migration (for example, because of [Prisma 6](#prisma-6)), your database changes as soon as you deploy. If the migration only adds tables, or columns that are optional or have a default, the old version still works with the changed database, so you can still go back. Otherwise, from then on you can only move forward.

3. **Add the new [callback URLs](#callback-urls)** if you use social auth and have a custom domain, and keep the old ones. Without a custom domain, your app keeps the server's address, so they don't change.

4. **Pause your CI** and anything else that deploys your app.

5. **Write down what you need to go back:** the current values of `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL`, and on Fly, the images and config files of both apps.

   <Tabs groupId="deploy-provider">
     <TabItem value="fly" label="Fly.io">
       Fly doesn't show the values of secrets, so read them on the running server. If your server stops when nobody uses it, open its address in your browser first, so it starts:

       ```shell
       fly ssh console --app <name>-server --command "printenv WASP_WEB_CLIENT_URL"
       fly ssh console --app <name>-server --command "printenv WASP_SERVER_URL"
       ```

       Write down the image of the latest release of both apps. The commands list the releases, newest first:

       ```shell
       fly releases --app <name>-server --image
       fly releases --app <name>-client --image
       ```

       Keep a copy of your current `fly-server.toml` and `fly-client.toml` outside your project, since you'll change them in the next steps. Stopping the client's service later deletes its machines, so these images and files are what you need to bring it back.
     </TabItem>
     <TabItem value="railway" label="Railway">
       Open the **Variables** tab of `<name>-server` in the [Railway dashboard](https://railway.com/dashboard), and copy the values as they are written. They can be references to other services, like `https://${{<name>-client.RAILWAY_PUBLIC_DOMAIN}}`. Railway keeps your old deployments in each service's **Deployments** tab, for a time that depends on your plan.
     </TabItem>
   </Tabs>

6. **Set the env vars that the new version requires** and your server doesn't have yet, for example `MCP_SECRET` if you enabled the [MCP server](./advanced/mcp.md). Use `fly secrets set --stage` on Fly, or `railway variable set --skip-deploys` on Railway, so the old server doesn't restart.

7. **Back up your database** with [`pg_dump`](https://www.postgresql.org/docs/current/app-pgdump.html).

   <Tabs groupId="deploy-provider">
     <TabItem value="fly" label="Fly.io">
       Open a connection to the database and keep it running:

       ```shell
       fly proxy 5433:5432 --app <name>-db
       ```

       In another terminal, run `pg_dump`. The user, password, and database name are in the server's `DATABASE_URL`, which you can read like the URLs in step 5:

       ```shell
       pg_dump --format custom --file backup.dump "postgres://<user>:<password>@localhost:5433/<database>"
       ```
     </TabItem>
     <TabItem value="railway" label="Railway">
       Copy the database's public address from the `DATABASE_PUBLIC_URL` variable of the `Postgres` service. If it doesn't have one, [enable public access](https://docs.railway.com/databases/postgresql) first. Then run:

       ```shell
       pg_dump --format custom --file backup.dump "<DATABASE_PUBLIC_URL>"
       ```

       Check that the database name at the end of that address is the one in the server's `DATABASE_URL`. If you created the database service yourself, it might not have `DATABASE_PUBLIC_URL`: build the address from its `RAILWAY_TCP_PROXY_DOMAIN` and `RAILWAY_TCP_PROXY_PORT` variables, and the user, password, and database name of the server's `DATABASE_URL`.
     </TabItem>
   </Tabs>

   `pg_dump` must have the same major version as your database, or a newer one. If yours is older, run it with Docker, for example `docker run --rm -v "$PWD:/backup" postgres:17 pg_dump --format custom --file /backup/backup.dump "<address>"`. Inside Docker, use `host.docker.internal` instead of `localhost`. If the password has special characters like `@`, [percent-encode them](https://developer.mozilla.org/en-US/docs/Glossary/Percent-encoding) in the address.

### Deploy the app as one service

Do these steps one after the other, without a long wait between them. If the old server restarts after the first one, it uses the new URLs, and your old client stops working.

1. **Set both URLs to your app's final address.** The final address is your custom domain, or the server's address if you don't have one. If you use `client.baseDir`, include it (for example, `https://myapp.com/my-app`), even if the current values don't have it.

   <Tabs groupId="deploy-provider">
     <TabItem value="fly" label="Fly.io">
       `--stage` saves the new values without restarting the old server:

       ```shell
       fly secrets set --stage --app <name>-server \
         WASP_WEB_CLIENT_URL=https://myapp.com \
         WASP_SERVER_URL=https://myapp.com
       ```

       Then rename `fly-server.toml` to `fly-app.toml`, and delete `fly-client.toml`:

       ```shell
       mv fly-server.toml fly-app.toml
       rm fly-client.toml
       ```
     </TabItem>
     <TabItem value="railway" label="Railway">
       `--skip-deploys` saves the new values without restarting the old server:

       ```shell
       railway variable set --skip-deploys --service <name>-server \
         WASP_WEB_CLIENT_URL=https://myapp.com \
         WASP_SERVER_URL=https://myapp.com
       ```
     </TabItem>
   </Tabs>

2. **Give your server a stop time, and on Railway, a health check.** The stop time lets your app finish the requests and Jobs in progress before it stops. The health check makes Railway keep the old version of your app running until the new one works. `wasp deploy` only sets them when it creates a service, so your existing server's service doesn't have them yet.

   <Tabs groupId="deploy-provider">
     <TabItem value="fly" label="Fly.io">
       Add this line to `fly-app.toml`, next to `primary_region` at the top:

       ```toml title="fly-app.toml"
       app = '<name>-server'
       primary_region = 'iad'
       # highlight-next-line
       kill_timeout = '30s'
       ```
     </TabItem>
     <TabItem value="railway" label="Railway">
       Set the draining time to 30 seconds, without restarting the old server:

       ```shell
       railway variable set --skip-deploys --service <name>-server \
         RAILWAY_DEPLOYMENT_DRAINING_SECONDS=30
       ```

       Then, in the **Settings** tab of `<name>-server`, add an HTTP health check with the path `/up`. If you use `client.baseDir`, add it to the start of the path, like `/my-app/up`. In that case, don't redeploy the old server after this: it answers on `/up`, not on `/my-app/up`, so its new deployment would never become healthy.
     </TabItem>
   </Tabs>

   If you remove them later, each deploy can take your app down for a moment, or stop it in the middle of a request or a Job.

3. **Deploy the new version.** Your app is down from here. If you use [client env vars](./deployment/env-vars.md#client-env-vars), set them in the command like before, but without `REACT_APP_API_URL`:

   <Tabs groupId="deploy-provider">
     <TabItem value="fly" label="Fly.io">
       ```shell
       REACT_APP_SOME_VAR_NAME=somevalue wasp deploy fly deploy
       ```
     </TabItem>
     <TabItem value="railway" label="Railway">
       ```shell
       REACT_APP_SOME_VAR_NAME=somevalue wasp deploy railway deploy <name>
       ```
     </TabItem>
   </Tabs>

4. **Check the app on the server's address.** Open a few pages, look at your data, and log in with a password if your app supports it. If you have a custom domain, social login only works once it points to the new version. `/up` should answer with JSON, not with a page. On Railway, if the new version doesn't start, the health check from step 2 keeps the old version running, and `wasp deploy` fails. On Fly, the new version replaces the old one, and `wasp deploy` might report success even if your app keeps crashing. So check `/up` even if the command succeeded. If it doesn't answer, look at the logs, with `fly logs --app <name>-server` or `railway logs --service <name>-server`. A common cause is a required env var that your server doesn't have yet.

5. **Move your domain from the client's service to the server's.** If you don't have a custom domain, skip this step, since your app is already on its final address.

   <Tabs groupId="deploy-provider">
     <TabItem value="fly" label="Fly.io">
       Create a certificate for your domain on the server's app, and update your DNS records to the ones the command prints:

       ```shell
       wasp deploy fly cmd certs create myapp.com
       ```
     </TabItem>
     <TabItem value="railway" label="Railway">
       In the **Settings** tab of `<name>-client`, remove the domain. Then add it in the **Settings** tab of `<name>-server`, with port `8080`, and update your DNS records to the new values Railway shows you.
     </TabItem>
   </Tabs>

   Your app is back once the DNS records and the certificate work.

6. **Check social login and the links in the emails you send**, and turn your CI on again. If you use Fly, commit `fly-app.toml` and the deletion of the old files first.

### Stop and delete the client's service

Once your app works on its final address, stop the client's service. Without a custom domain, this is when the old address stops answering, so your users don't end up on an old client that can't reach your server:

- On Fly, run `fly scale count 0 --app <name>-client`. To start it again, run `fly deploy --app <name>-client --config fly-client.toml --ha=false --image <image>`, with your old `fly-client.toml` and the image from `fly releases --app <name>-client --image`. Then check its memory with `fly scale show --app <name>-client`, since a new machine gets Fly's default size unless `fly-client.toml` sets one.
- On Railway, run `railway down --service <name>-client`. To start it again, redeploy its last deployment in the service's **Deployments** tab.

Keep the stopped service and the old callback URLs for a few days, because you need them to go back. After that:

1. On Railway, check that `WASP_WEB_CLIENT_URL` on `<name>-server` isn't a reference to the client's service. If it still is, your app might not start again once you delete the client.
2. Delete `<name>-client`, and only that. On Fly, run `fly apps destroy <name>-client`. On Railway, use the service's **Settings** tab.
3. If you added new callback URLs, remove the old ones from your login providers.

### Going back

What you can do depends on how far you got:

| Situation                                                   | What to do                                                                                                                                                      |
| ----------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| The deployment failed, and the old server still runs        | Fix the problem and deploy again. Or restore both URLs and the old config files.                                     |
| The new version runs, and it didn't change your database    | Restore both URLs and the old config files, put the old server back, start `<name>-client` again if you stopped it, and move the domain back to it. You keep the data your users created meanwhile. |
| The new version changed your database                       | If it only added tables or optional columns, go back like in the previous row. Otherwise, don't go back: fix the new version and deploy again. As a last resort, restore your backup, which loses everything your users did since. |

There are two ways to put the old server back:

- **Use the image your provider kept.** It's faster, but it might be gone.
  - On Railway, roll back the last deployment of the old version in the service's **Deployments** tab. How long Railway keeps old images [depends on your plan](https://docs.railway.com/deployments/deployment-actions#rollback). A rollback brings back that deployment's image and settings, but not the service's variables. So first set the URLs back with `railway variable set --skip-deploys`, and delete the variables you added for the new version.
  - On Fly, put back the old files `fly-server.toml` and `fly-client.toml`, and set the old URLs with `fly secrets set --stage --app <name>-server`. Then deploy the images you wrote down, first the server's and then the client's:

    ```shell
    fly deploy --app <name>-server --config fly-server.toml --image <server image>
    fly deploy --app <name>-client --config fly-client.toml --ha=false --image <client image>
    ```

    If you stopped the client's service, the second command creates a new machine. It gets Fly's default size unless `fly-client.toml` sets one, so check it with `fly scale show --app <name>-client`.
- **Deploy the old commit again** with Wasp 0.26. It's slower, but it doesn't depend on what your provider kept. On Railway, if you use `client.baseDir`, change the health check's path of `<name>-server` back to `/up` first. The old server only answers there, so Railway wouldn't switch to it.
