---
title: "Server config in Wasp: setupFn, onError, and middleware"
sidebar_label: Server config
description: "Configure the Wasp server in the app spec: a setupFn runs on start, for example to add a custom route, and can clean up on stop, onError receives unexpected errors, and middlewareConfigFn changes global middleware."
---

import { CardLink } from "@site/src/components/CardLink";
import { ShowForTs, ShowForJs } from "@site/src/components/TsJsHelpers";

# Server config

You can configure the behavior of the server via the `server` field of the `app` spec:

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";
import {
  myMiddlewareConfigFn,
  mySetupFunction,
} from "./src/myServerSetupCode" with { type: "ref" };

export default app({
  name: "MyApp",
  server: {
    setupFn: mySetupFunction,
    middlewareConfigFn: myMiddlewareConfigFn,
  },
  // ...
});
```

## Setup Function {#setup-function}

<ShowForTs>
  `setupFn` declares a TypeScript function that runs when the server starts, before it handles any request.
</ShowForTs>

<ShowForJs>
  `setupFn` declares a JavaScript function that runs when the server starts, before it handles any request.
</ShowForJs>

### Adding a Custom Route

As an example, adding a custom route would look something like:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/myServerSetupCode.js"
    export const mySetupFunction = async ({ app }) => {
      addCustomRoute(app);
    };

    function addCustomRoute(app) {
      app.get("/customRoute", (_req, res) => {
        res.send("I am a custom route");
      });
    }
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/myServerSetupCode.ts"
    import { ServerSetupFn } from "wasp/server";
    import { Application } from "express";

    export const mySetupFunction: ServerSetupFn = async ({ app }) => {
      addCustomRoute(app);
    };

    function addCustomRoute(app: Application) {
      app.get("/customRoute", (_req, res) => {
        res.send("I am a custom route");
      });
    }
    ```
  </TabItem>
</Tabs>

Your app's pages, APIs, and files share one address, so pick a path that none of them uses. Wasp reports an error when an `api` and a page clash, but it can't check the routes you add here.

The same goes for middleware. If you call `app.use()` without a path, your middleware runs for every request except the ones for files, including the requests for your pages. To run it only for some of your APIs, pass a path, like `app.use("/external-api", myMiddleware)`.

### Cleaning Up What You Start {#cleaning-up}

If your setup function starts something that keeps running, like a timer or a connection, return a function that stops it:

```ts title="src/myServerSetupCode.ts" auto-js
import type { ServerSetupFn } from "wasp/server"

export const mySetupFunction: ServerSetupFn = async () => {
  const timer = setInterval(refreshExchangeRates, 60_000)

  return () => {
    clearInterval(timer)
  }
}
```

Wasp calls it, and waits for it if it's `async`:

- **When the server stops**, before it closes the database connections, so you can still use your entities. Keep it short, because hosting providers usually kill an app that takes more than 30 seconds to stop.
- **In development, before it runs your changed code.** `wasp dev` runs your server code again in the same process, so without a cleanup function you'd have one more timer or connection after each change.

Because of that, avoid starting timers and connections outside of `setupFn`. Wasp can't stop those, so they pile up until you restart `wasp dev`.

If your cleanup function throws an error, Wasp logs it, passes it to your [`server.onError`](#handling-unexpected-errors) function with the `"shutdown"` source, and continues.

### Adding a Custom Error Handler

Wasp's error handler runs after `setupFn`, so an Express error handler you add there receives every error first, including the ones from Wasp's routes. Pass the errors you don't handle on to Wasp with `next(error)`.

Wasp doesn't see the errors your handler answers, so it doesn't log them or pass them to your [`server.onError`](#handling-unexpected-errors) function. To report them anyway, call your [`ServerOnErrorFn`](../../api/wasp/server.md#serveronerrorfn) from your handler, e.g. `onServerError(error, { source: "request" })`.

### Storing Some Values for Later Use

In case you want to store some values for later use, or to be accessed by the [Operations](../../features/data/operations/overview), you do that in the `setupFn` function.

Dummy example of such a function and its usage:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/myServerSetupCode.js"
    let someResource = undefined;

    export const mySetupFunction = async () => {
      // Let's pretend functions setUpSomeResource and startSomeCronJob
      // are implemented below or imported from another file.
      someResource = await setUpSomeResource();
      const stopSomeCronJob = startSomeCronJob();

      return async () => {
        stopSomeCronJob();
        await someResource.close();
      };
    };

    export const getSomeResource = () => someResource;
    ```

    ```js title="src/queries.js"
    import { getSomeResource } from "./myServerSetupCode.js";

    // ...

    export const someQuery = async (args, context) => {
      const someResource = getSomeResource();
      return queryDataFromSomeResource(args, someResource);
    };
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/myServerSetupCode.ts"
    import { type ServerSetupFn } from "wasp/server";

    let someResource: SomeResource | undefined;

    export const mySetupFunction: ServerSetupFn = async () => {
      // Let's pretend functions setUpSomeResource and startSomeCronJob
      // are implemented below or imported from another file.
      someResource = await setUpSomeResource();
      const stopSomeCronJob = startSomeCronJob();

      return async () => {
        stopSomeCronJob();
        await someResource.close();
      };
    };

    export const getSomeResource = () => someResource;
    ```

    ```ts title="src/queries.ts"
    import { type SomeQuery } from "wasp/server/operations";
    import { getSomeResource } from "./myServerSetupCode.js";

    // ...

    export const someQuery: SomeQuery<...> = async (args, context) => {
      const someResource = getSomeResource();
      return queryDataFromSomeResource(args, someResource);
    };
    ```
  </TabItem>
</Tabs>

:::note
The recommended way is to put the variable in the same module where you defined the setup function and then expose additional functions for reading those values, which you can then import directly from Operations and use.

This effectively turns your module into a singleton whose construction is performed on server start.
:::

For the full description of the `setupFn` field, check the [`Server` API Reference](../../api/@wasp/spec.md#setupfn-1).

## Handling Unexpected Errors {#handling-unexpected-errors}

`onError` declares a function that Wasp calls with every unexpected error on the server. Wasp logs the error first, so use the function for anything on top of that, like sending the error to an error tracking service.

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";
import { onServerError } from "./src/serverErrors" with { type: "ref" };

export default app({
  // ...
  server: {
    onError: onServerError,
  },
});
```

The function receives the error and a context whose `source` says where the error happened:

```ts title="src/serverErrors.ts" auto-js
import type { ServerOnErrorFn } from "wasp/server";

export const onServerError: ServerOnErrorFn = (error, context) => {
  if (context.source === "job") {
    console.log(`The ${context.jobName} job failed.`);
  }
  // Let's pretend that `errorTracker` exists.
  errorTracker.capture(error, { source: context.source });
};
```

An [`HttpError`](../../features/data/operations/queries.md#error-handling) you throw while handling a request is unexpected only with a status of 500 or above. A lower status means you sent the error on purpose, so Wasp doesn't call the function for it.

For every `source` and the rules for when Wasp calls the function, check the [`ServerOnErrorFn` API Reference](../../api/wasp/server.md#serveronerrorfn).

For the full description of the `onError` field, check the [`Server` API Reference](../../api/@wasp/spec.md#onerror-1).

## Middleware Config Function

You can configure the global middleware via the `middlewareConfigFn`. This will modify the middleware stack for all operations and APIs.

Read more in the [configuring middleware section](./middleware#1-customize-global-middleware).

## Working Directory

The server runs with your project's root directory as its working directory, both with `wasp dev` and in production. Relative paths in your server code, like `fs.readFile("src/data/countries.json")` or an `uploads/` folder for file uploads, resolve from the project root.

:::caution Don't write files into `src/` at runtime
`wasp dev` watches your project's `src/` folder and top-level files. If your server writes there, `wasp dev` runs your server code again or rebuilds your app, and a server that writes into `src/` on startup gets stuck in a loop. Write files to a subfolder of the project root instead, like `uploads/`.
:::

In the Docker image that `wasp build` generates, the project root is `/app`. The image doesn't include your project's files, so if your server reads any of them at runtime, keep them in `src/` and copy them into the image with a [custom Dockerfile](../../deployment/methods/overview.md#customizing-the-dockerfile):

```dockerfile title="Dockerfile"
COPY src/data/ /app/src/data/
```

## Trace Dependencies

Your app's Docker image contains only the files Wasp finds by following the server's imports. If a package loads files in a non-standard way, for example static assets it serves from a folder, list it in `traceDeps` so Wasp copies those files too.

Read more in the [deployment section](../../deployment/methods/overview#missing-files-in-the-docker-image).

## API Reference

<CardLink
  to="../../api/@wasp/spec#server-1"
  kind="api"
  title="Server"
  description="All the options for the server field of the app spec."
/>

<CardLink
  to="../../api/wasp/server#serversetupfn"
  kind="api"
  title="ServerSetupFn"
  description="The type of your setupFn function."
/>

<CardLink
  to="../../api/wasp/server#serveronerrorfn"
  kind="api"
  title="ServerOnErrorFn"
  description="The type of your onError function."
/>

<CardLink
  to="../../api/wasp/server#middlewareconfigfn"
  kind="api"
  title="MiddlewareConfigFn"
  description="The type of your middlewareConfigFn function."
/>
