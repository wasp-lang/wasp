---
title: "Queries: fetch data from the server in Wasp"
sidebar_label: Queries
description: "Use Queries to fetch data in a Wasp app: declare a query in the spec, implement it in Node.js, call it with the useQuery hook and use Entities inside it."
---

import { CardLink } from '@site/src/components/CardLink';
import SuperjsonNote from './_superjson-note.md';
import ReferencingCodeFromSrcNote from '../../../_referencing-code-from-src-note.md';

# Queries

We'll explain what Queries are and how to use them. If you're looking for a detailed API specification, skip ahead to the [API Reference](#api-reference).

You can use Queries to fetch data from the server. They shouldn't modify the server's state.
Fetching all comments on a blog post, a list of users that liked a video, information about a single product based on its ID... All of these are perfect use cases for a Query.

:::tip
Queries are fairly similar to Actions in terms of their API.
Therefore, if you're already familiar with Actions, you might find reading the entire guide repetitive.

We instead recommend skipping ahead and only reading [the differences between Queries and Actions](./actions#differences-between-queries-and-actions), and consulting the [API Reference](#api-reference) as needed.
:::

## Working with Queries

You declare queries in the Wasp file and implement them using NodeJS. Wasp not only runs these queries within the server's context but also creates code that enables you to call them from any part of your codebase, whether it's on the client or server side.

This means you don't have to build an HTTP API for your query, manage server-side request handling, or even deal with client-side response handling and caching.
Instead, just concentrate on implementing the business logic inside your query, and let Wasp handle the rest!

To create a Query, you must:

1. Declare the Query in Wasp using the `query` spec.
2. Define the Query's NodeJS implementation.

After completing these two steps, you'll be able to use the Query from any point in your code.

### Specifying Queries

To create a Query in Wasp, we begin with a `query` spec.

Let's declare two Queries - one to fetch all tasks, and another to fetch tasks based on a filter, such as whether a task is done:

```ts title="main.wasp.ts"
import { app, query } from "@wasp/spec"
import { getAllTasks, getFilteredTasks } from "./src/queries" with { type: "ref" }

export default app({
  // ...
  spec: [
    query(getAllTasks),
    query(getFilteredTasks),
  ],
})
```

<small>
  If you want to know about all supported options for the `query` spec, take a look at the [API Reference](#api-reference).
</small>

<ReferencingCodeFromSrcNote />

:::info
You might have noticed that we told Wasp to import Query implementations that don't yet exist. Don't worry about that for now. We'll write the implementations imported from `queries.{js,ts}` in the next section.

It's a good idea to start with the high-level concept (the Query spec in the Wasp file) and only then deal with the implementation details (the Query's implementation in JavaScript).
:::

After declaring a Wasp Query, Wasp derives the Query's name from the function you pass to `query`. For example, `query(getFilteredTasks)` creates a Query named `getFilteredTasks`.

Two important things then happen:

- Wasp **generates a server-side NodeJS function** with the Query's name.

- Wasp **generates a client-side JavaScript function** with the Query's name (e.g., `getFilteredTasks`).
  Its first argument is any serializable data you wish to use inside the Query (usually an object).
  Wasp will send this data over the network and pass it into the Query's implementation as its first positional argument (more on this when we look at the implementations).
  Its optional second argument sets a [timeout or cancels the call](#timeouts-and-cancellation).
  Such an abstraction works thanks to an HTTP API route handler Wasp generates on the server, which calls the Query's NodeJS implementation under the hood.

Generating these two functions ensures a similar calling interface across the entire app (both client and server).

### Implementing Queries in Node

Now that we've declared the Query, what remains is to implement it.
We've instructed Wasp to look for the Queries' implementations in the file `src/queries.{js,ts}`, so that's where we should export them from.

Here's how you might implement the previously declared Queries `getAllTasks` and `getFilteredTasks`:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/queries.js"
    // our "database"
    const tasks = [
      { id: 1, description: "Buy some eggs", isDone: true },
      { id: 2, description: "Make an omelette", isDone: false },
      { id: 3, description: "Eat breakfast", isDone: false },
    ]

    // You don't need to use the arguments if you don't need them
    export const getAllTasks = () => {
      return tasks
    }

    // The 'args' object is something sent by the caller (most often from the client)
    export const getFilteredTasks = (args) => {
      const { isDone } = args
      return tasks.filter((task) => task.isDone === isDone)
    }
    ```

    <SuperjsonNote />
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/queries.ts"
    import { type GetAllTasks, type GetFilteredTasks } from "wasp/server/operations"

    type Task = {
      id: number
      description: string
      isDone: boolean
    }

    // our "database"
    const tasks: Task[] = [
      { id: 1, description: "Buy some eggs", isDone: true },
      { id: 2, description: "Make an omelette", isDone: false },
      { id: 3, description: "Eat breakfast", isDone: false },
    ]

    // You don't need to use the arguments if you don't need them
    export const getAllTasks: GetAllTasks<void, Task[]> = () => {
      return tasks
    }

    // The 'args' object is something sent by the caller (most often from the client)
    export const getFilteredTasks: GetFilteredTasks<
      Pick<Task, "isDone">,
      Task[]
    > = (args) => {
      const { isDone } = args
      return tasks.filter((task) => task.isDone === isDone)
    }
    ```

    <SuperjsonNote />

    #### Type support for Queries

    Wasp automatically generates the types `GetAllTasks` and `GetFilteredTasks` based on your Wasp file's specs:

    - `GetAllTasks` is a generic type automatically generated by Wasp, based on the Query spec for `getAllTasks`.
    - `GetFilteredTasks` is also a generic type automatically generated by Wasp, based on the Query spec for `getFilteredTasks`.

    Use these types to type the Query's implementation.
    It's optional but very helpful since doing so properly types the Query's context.

    In this case, TypeScript will know the `context.entities` object must include the `Task` entity.
    TypeScript also knows whether the `context` object includes user information (it depends on whether your Query uses auth).

    The generated types are generic and accept two optional type arguments: `Input` and `Output`.

    1. `Input` - The argument (the payload) received by the Query function.
    2. `Output` - The Query function's return type.

    Use these type arguments to type the Query's inputs and outputs.

    <details>
      <summary>Explanation for the example above</summary>

      The above code says that the Query `getAllTasks` doesn't expect any arguments (its input type is `void`), but it does return a list of tasks (its output type is `Task[]`).

      On the other hand, the Query `getFilteredTasks` expects an object of type `{ isDone: boolean }`. This type is derived from the `Task` entity type.

      If you don't care about typing the Query's inputs and outputs, you can omit both type arguments. TypeScript will then infer the most general types (`never` for the input and `Payload`, any serializable value, for the output).

      Specifying `Input` or `Output` is completely optional, but we highly recommended it. Doing so gives you:

      - Type support for the arguments and the return value inside the implementation.
      - **Full-stack type safety**. We'll explore what this means when we discuss calling the Query from the client.
    </details>

    Read more about type support for implementing Queries in the [API Reference](#implementing-queries).

    :::tip Inferring the return type

    If you don't want to explicitly type the Query's return value, the `satisfies` keyword tells TypeScript to infer it automatically:

    ```typescript
    const getFoo = (async (_args, context) => {
      const foos = await context.entities.Foo.findMany()
      return {
        foos,
        message: "Here are some foos!",
        queriedAt: new Date(),
      }
    }) satisfies GetFoo
    ```

    From the snippet above, TypeScript knows:

    1. The correct type for `context`.
    2. The Query's return type is `{ foos: Foo[], message: string, queriedAt: Date }`.

    If you don't need the context, you can skip specifying the Query's type (and arguments):

    ```typescript
    const getFoo = () => ({ name: "Foo", date: new Date() })
    ```

    :::
  </TabItem>
</Tabs>

<small>
  For a detailed explanation of the Query definition API (more precisely, its arguments and return values), check the [API Reference](#api-reference).
</small>

### Using Queries

#### Using Queries on the client

To call a Query on the client, you can import it from `wasp/client/operations` and call it directly.

The usage doesn't change depending on whether the Query is authenticated or not.
Wasp authenticates the logged-in user in the background.

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js
    import { getAllTasks, getFilteredTasks } from "wasp/client/operations"

    // ...

    const allTasks = await getAllTasks()
    const doneTasks = await getFilteredTasks({ isDone: true })
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts
    import { getAllTasks, getFilteredTasks } from "wasp/client/operations"

    // TypeScript automatically infers the return values and type-checks
    // the payloads.
    const allTasks = await getAllTasks()
    const doneTasks = await getFilteredTasks({ isDone: true })
    ```

    Wasp supports **automatic full-stack type safety**.
    You only need to specify the Query's type in its server-side definition, and the client code will automatically know its API payload types.
  </TabItem>
</Tabs>

#### Using Queries on the server

Calling a Query on the server is similar to calling it on the client.

Here's what you have to do differently:

- Import Queries from `wasp/server/operations` instead of `wasp/client/operations`.
- Make sure you pass in a `context` object with the `user` field to authenticated Queries.
  - Note that you don't have to pass other parts of the `context` object, like Entities, those will get injected automatically.

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js
    import { getAllTasks, getFilteredTasks } from "wasp/server/operations"


    const user = // Get an AuthUser object, e.g., from context.user in an operation.

    // ...

    const allTasks = await getAllTasks({ user })
    const doneTasks = await getFilteredTasks({ isDone: true }, { user })
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts
    import { getAllTasks, getFilteredTasks } from "wasp/server/operations"

    const user = // Get an AuthUser object, e.g., from context.user in an operation.

    // TypeScript automatically infers the return values and type-checks
    // the payloads.
    const allTasks = await getAllTasks({ user })
    const doneTasks = await getFilteredTasks({ isDone: true }, { user })
    ```
  </TabItem>
</Tabs>

#### The `useQuery` hook

When using Queries on the client, you can make them reactive with the `useQuery` hook.
This hook comes bundled with Wasp and is a thin wrapper around the `useQuery` hook from [_react-query_](https://github.com/tannerlinsley/react-query). The only difference is that you don't need to supply the key - Wasp handles this for you automatically.

Here's an example of calling the Queries using the `useQuery` hook:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```jsx title="src/MainPage.jsx"
    import React from "react"
    import { useQuery, getAllTasks, getFilteredTasks } from "wasp/client/operations"

    const MainPage = () => {
      const { data: allTasks, error: error1 } = useQuery(getAllTasks)
      const { data: doneTasks, error: error2 } = useQuery(getFilteredTasks, {
        isDone: true,
      })

      if (error1 !== null || error2 !== null) {
        return <div>There was an error</div>
      }

      return (
        <div>
          <h2>All Tasks</h2>
          {allTasks && allTasks.length > 0
            ? allTasks.map((task) => <Task key={task.id} {...task} />)
            : "No tasks"}

          <h2>Finished Tasks</h2>
          {doneTasks && doneTasks.length > 0
            ? doneTasks.map((task) => <Task key={task.id} {...task} />)
            : "No finished tasks"}
        </div>
      )
    }

    const Task = ({ description, isDone }) => {
      return (
        <div>
          <p>
            <strong>Description: </strong>
            {description}
          </p>
          <p>
            <strong>Is done: </strong>
            {isDone ? "Yes" : "No"}
          </p>
        </div>
      )
    }

    export default MainPage
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```tsx title="src/MainPage.tsx"
    import React from "react"
    import { type Task } from "wasp/entities"
    import { useQuery, getAllTasks, getFilteredTasks } from "wasp/client/operations"

    const MainPage = () => {
      // TypeScript automatically infers return values and type-checks payload types.
      const { data: allTasks, error: error1 } = useQuery(getAllTasks)
      const { data: doneTasks, error: error2 } = useQuery(getFilteredTasks, {
        isDone: true,
      })

      if (error1 !== null || error2 !== null) {
        return <div>There was an error</div>
      }

      return (
        <div>
          <h2>All Tasks</h2>
          {allTasks && allTasks.length > 0
            ? allTasks.map((task) => <Task key={task.id} {...task} />)
            : "No tasks"}

          <h2>Finished Tasks</h2>
          {doneTasks && doneTasks.length > 0
            ? doneTasks.map((task) => <Task key={task.id} {...task} />)
            : "No finished tasks"}
        </div>
      )
    }

    const Task = ({ description, isDone }: Task) => {
      return (
        <div>
          <p>
            <strong>Description: </strong>
            {description}
          </p>
          <p>
            <strong>Is done: </strong>
            {isDone ? "Yes" : "No"}
          </p>
        </div>
      )
    }

    export default MainPage
    ```

    Notice how you don't need to annotate the Query's return value type. Wasp automatically infers it from the Query's backend implementation. This is **full-stack type safety**: the types on the client always match the types on the server.
  </TabItem>
</Tabs>

<small>
  For a detailed specification of the `useQuery` hook, check the [API Reference](#api-reference).
</small>

### Error Handling

When your Query's NodeJS implementation throws an error, Wasp checks what kind of error it is, in this order:

1. If it is an `HttpError`, the client receives the error as is, with its status code, `message`, and `data`.
2. If it has a valid `status` or `statusCode` field, like the [`http-errors`](https://github.com/jshttp/http-errors) errors that Express middleware throw, the client receives the closest `HttpError` Wasp can build from it. Its message is replaced with a generic one, unless the error explicitly allows showing it (e.g. with the `expose` field of `http-errors`).
3. If it is anything else, the client receives a generic `500 Internal Server Error`.

In the last two cases, Wasp hides the error's details, so you don't leak sensitive information by accident. The exception is development, where the response also includes the error's message and stack to help you debug. Wasp also logs these errors on the server when their status code is `500` or above.

To send error details to the client, throw an `HttpError`:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/queries.js"
    import { HttpError } from "wasp/errors"

    export const getAllTasks = async (args, context) => {
      throw new HttpError(403, "You can't do this!", { data: { foo: "bar" } })
    }
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/queries.ts"
    import { type GetAllTasks } from "wasp/server/operations"
    import { HttpError } from "wasp/errors"

    export const getAllTasks: GetAllTasks = async (args, context) => {
      throw new HttpError(403, "You can't do this!", { data: { foo: "bar" } })
    }
    ```
  </TabItem>
</Tabs>

To also set response headers, e.g. `Retry-After`, pass `headers` in the options:

```js
throw new HttpError(429, "Too many requests", { headers: { "Retry-After": "60" } })
```

Only put information in an `HttpError` that is safe to show to the user.

On the client, the failed Query throws an `HttpError` with the same status code, `message`, and `data`. Other unexpected failures, like a network error, throw generic `Error` instances, so make sure the error is an instance of `HttpError` before reading these fields:

```tsx title="src/MainPage.tsx" auto-js
import { getAllTasks, useQuery } from "wasp/client/operations";
import { HttpError } from "wasp/errors";

export const MainPage = () => {
  const { data: tasks, error } = useQuery(getAllTasks);

  if (error instanceof HttpError && error.status === 403) {
    return <div>{error.message}</div>;
  }
  // ...
};
```

#### Reading the Error's `Request` and `Response`

On the client, an `HttpError` also has the [`Response`](https://developer.mozilla.org/en-US/docs/Web/API/Response) that the server sent. Use it when you need more than the status code, `message`, and `data`, for example to read a response header:

```ts
if (error instanceof HttpError && error.status === 429) {
  const retryAfter = error.response.headers.get("Retry-After");
}
```

The body of the `Response` is already read into `message` and `data`, so don't read it again.

To look at the [`Request`](https://developer.mozilla.org/en-US/docs/Web/API/Request) that failed, use `error.cause.request`. The `cause` is the error that [ky](https://github.com/sindresorhus/ky#httperror), the HTTP client Wasp uses, threw.

When a Query fails, `useQuery` retries it a few times before giving up.
Client errors like `401` or `404` are the exception: retrying won't change the result, so `useQuery` reports them right away. `408` and `429` are still retried, since they can succeed on a later attempt. Queries that [time out or are cancelled](#timeouts-and-cancellation) aren't retried either.
To change this, set `retry` for a [single Query](../../../api/wasp/client/operations.md#usequery) or [for all Queries](../../../advanced/client-customization/client-config.md#overriding-default-behaviour-for-queries).

### Timeouts and cancellation

A Query call waits for the server's response for as long as it takes. To give up sooner, or to cancel the call yourself, pass the call options as the second argument:

```ts auto-js
import { getFilteredTasks } from "wasp/client/operations";

const controller = new AbortController();

const doneTasks = await getFilteredTasks(
  { isDone: true },
  { timeout: 5_000, signal: controller.signal },
);
```

- `timeout` is the number of milliseconds to wait for the response. When it runs out, the call rejects with [ky](https://github.com/sindresorhus/ky#timeouterror)'s `TimeoutError` (its `name` is `"TimeoutError"`). The default, `false`, means no timeout.
- `signal` is an [`AbortSignal`](https://developer.mozilla.org/en-US/docs/Web/API/AbortSignal) that cancels the call. When you abort it, the call rejects with the signal's `reason`, by default a `DOMException` named `"AbortError"`.

If the Query takes no payload, pass `undefined` as the first argument: `getAllTasks(undefined, { timeout: 5_000 })`.

`useQuery` takes the `timeout` in its options, next to _react-query_'s options:

```tsx title="src/MainPage.tsx" auto-js
import { getAllTasks, useQuery } from "wasp/client/operations";

export const MainPage = () => {
  const { data: tasks } = useQuery(getAllTasks, undefined, { timeout: 5_000 });
  // ...
};
```

You don't pass a `signal` to `useQuery`, since _react-query_ provides one. When _react-query_ cancels the Query, the HTTP request is cancelled too. This happens, for example, when the last component using the Query unmounts before the response arrives.

#### Stopping the work on the server

When a call times out or is cancelled, the client stops waiting, but the Query keeps running on the server. To stop work nobody is waiting for, use `context.signal`. It's an `AbortSignal` that aborts when the client disconnects before receiving the response, e.g. because the call timed out or was cancelled, or because the user closed the tab.

Wasp doesn't stop your Query when the signal aborts. Pass the signal to the APIs that accept one, like `fetch`:

```ts title="src/queries.ts" auto-js
import type { GetForecast } from "wasp/server/operations";

type Forecast = { temperature: number; summary: string };

export const getForecast: GetForecast<{ city: string }, Forecast> = async (
  args,
  context,
) => {
  const url = new URL("https://weather.example.com/forecast");
  url.searchParams.set("city", args.city);

  // If the client disconnects, `fetch` stops waiting for the weather API.
  const response = await fetch(url, { signal: context.signal });
  return response.json();
};
```

You don't need to catch the error that `fetch` throws when the signal aborts. Once the client has disconnected, Wasp doesn't treat an `AbortError` as an unexpected error, so it doesn't log it or pass it to your [server `onError` function](../../../advanced/server-customization/server-config.md#handling-unexpected-errors).

For work that doesn't take a signal, like Prisma queries, check `context.signal.aborted` or call `context.signal.throwIfAborted()` between the steps. Some hosting platforms and proxies don't tell the server when the client disconnects, so don't rely on the signal to keep your data correct.

When you [call a Query from server code](#using-queries-on-the-server), its `context.signal` never aborts. To let a Query that uses auth learn when the client disconnects, pass the calling Operation's signal in the context, next to the user: `getForecast(args, { user: context.user, signal: context.signal })`.

### Using Entities in Queries

In most cases, resources used in Queries will be [Entities](../entities.md).
To use an Entity in your Query, add it to the `query` spec in Wasp:

```ts title="main.wasp.ts"
import { app, query } from "@wasp/spec"
import { getAllTasks, getFilteredTasks } from "./src/queries" with { type: "ref" }

export default app({
  // ...
  spec: [
    query(getAllTasks, { entities: ["Task"] }),
    query(getFilteredTasks, { entities: ["Task"] }),
  ],
})
```

Wasp will inject the specified Entity into the Query's `context` argument, giving you access to the Entity's Prisma API:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/queries.js"
    export const getAllTasks = async (args, context) => {
      return context.entities.Task.findMany({})
    }

    export const getFilteredTasks = async (args, context) => {
      return context.entities.Task.findMany({
        where: { isDone: args.isDone },
      })
    }
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/queries.ts"
    import { type Task } from "wasp/entities"
    import { type GetAllTasks, type GetFilteredTasks } from "wasp/server/operations"

    export const getAllTasks: GetAllTasks<void, Task[]> = async (args, context) => {
      return context.entities.Task.findMany({})
    }

    export const getFilteredTasks: GetFilteredTasks<
      Pick<Task, "isDone">,
      Task[]
    > = async (args, context) => {
      return context.entities.Task.findMany({
        where: { isDone: args.isDone },
      })
    }
    ```

    Again, annotating the Queries is optional, but greatly improves **full-stack type safety**.
  </TabItem>
</Tabs>

The object `context.entities.Task` exposes `prisma.task` from [Prisma's CRUD API](https://www.prisma.io/docs/reference/tools-and-interfaces/prisma-client/crud).

## API Reference

### Specifying Queries

<CardLink
  to="../../../api/@wasp/spec#query-1"
  kind="api"
  title="query"
  description="All the options for declaring a query in the Wasp Spec."
/>

<CardLink
  to="../../../api/wasp/client/operations"
  kind="api"
  title="wasp/client/operations"
  description="The functions Wasp generates for calling your Queries on the client."
/>

<CardLink
  to="../../../api/wasp/server/operations"
  kind="api"
  title="wasp/server/operations"
  description="The functions Wasp generates for calling your Queries on the server, and the types for implementing them."
/>

### Implementing Queries

<CardLink
  to="../../../api/wasp/server/operations#authenticatedquerydefinition"
  kind="api"
  title="AuthenticatedQueryDefinition"
  description="The arguments and return value of a Query's implementation, and the generic type Wasp generates for typing it."
/>

<CardLink
  to="../../../api/wasp/server/operations#unauthenticatedquerydefinition"
  kind="api"
  title="UnauthenticatedQueryDefinition"
  description="The same, for Queries that don't use auth."
/>

<CardLink
  to="../../../api/wasp/errors#httperror"
  kind="api"
  title="HttpError"
  description="The error for an HTTP error response, which you throw on the server and read on the client."
/>

### The `useQuery` Hook

<CardLink
  to="../../../api/wasp/client/operations#usequery"
  kind="api"
  title="useQuery"
  description="All the arguments of the useQuery hook."
/>
