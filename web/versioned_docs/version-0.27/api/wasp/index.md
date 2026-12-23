<!-- This is the user-facing intro of the API reference. For the developer-facing docs, see README.md. -->

# wasp

The `wasp` package is the Wasp SDK: the code you import from your app's source files to use Wasp's features, such as operations, auth, and the router.

```ts title="src/MainPage.tsx"
import { useAuth } from "wasp/client/auth";
import { getTasks, useQuery } from "wasp/client/operations";
```

Each of the modules below is a path you can import from.

## Getting the package

You don't need to install anything, and the package isn't published to npm. The Wasp CLI generates it specifically for your app, based on your Wasp Spec and Prisma schema, and sets it up as a dependency in your project.

## Modules

| Module | Description |
| ------ | ------ |
| [auth](auth.md) | Auth APIs you can use both on the client and on the server: the [AuthUser](auth.md#authuser) type of the logged-in user, and helpers for [reading auth data from a user entity object](https://wasp.sh/docs/features/auth/entities#getting-auth-data-from-the-user-object), and [definePasswordValidationSchema](auth.md#definepasswordvalidationschema) for setting your own password rules. |
| [auth/providers](auth/providers.md) | Types of the extra signup fields you define for your auth methods. |
| [client](client.md) | Runtime configuration and environment variables of your app's client. |
| [client/api](client/api.md) | An HTTP client for calling your app's server, including your [custom APIs](https://wasp.sh/docs/features/apis). |
| [client/auth](client/auth.md) | Client-side auth APIs: getting the logged-in user, logging out, the generated [Auth UI](https://wasp.sh/docs/features/auth/ui) components, and the functions and helpers for building your own auth UI. |
| [client/mcp](client/mcp.md) | Experimental. Client components and hooks for your app's [MCP server](https://wasp.sh/docs/advanced/mcp). |
| [client/operations](client/operations.md) | Client-side APIs for calling your [Queries](https://wasp.sh/docs/features/data/operations/queries) and [Actions](https://wasp.sh/docs/features/data/operations/actions). |
| [client/router](client/router.md) | Type-safe links and URLs for the [routes](https://wasp.sh/docs/features/pages-and-routes) you declare in your Wasp Spec. |
| [client/test](client/test.md) | Helpers for [testing](https://wasp.sh/docs/advanced/testing) your client code with [Vitest](https://vitest.dev/) and [React Testing Library](https://testing-library.com/docs/react-testing-library/intro/). The helper for configuring Vitest is in [`wasp/test`](test.md). |
| [client/vite](client/vite.md) | The Vite plugin that your app's client needs. |
| [client/webSocket](client/webSocket.md) | React hooks for using your app's [WebSocket](https://wasp.sh/docs/features/websockets) server from the client. Only available if your app sets the [`webSocket`](../@wasp/spec.md#websocket-1) field of the app spec. |
| [entities](entities.md) | Types for your app's [Entities](https://wasp.sh/docs/features/data/entities), which you can use on both the server and the client. |
| [env](env.md) | Helper for defining the validation schemas of your app's environment variables. |
| [errors](errors.md) | `HttpError`, the error for HTTP error responses, and its types. |
| [server](server.md) | Server-side APIs you can use in your Operations, APIs, Jobs, and server setup code. |
| [server/api](server/api.md) | Types for implementing your app's [APIs](https://wasp.sh/docs/features/apis) (custom HTTP endpoints). |
| [server/auth](server/auth.md) | Server-side auth APIs: types for your [auth hooks](https://wasp.sh/docs/features/auth/hooks), defining extra signup fields, helpers for working with users' auth identities, the validators Wasp uses in its default auth flows, and the OAuth clients of your social auth providers. You can use the helpers and the validators in [custom sign-up actions](https://wasp.sh/docs/features/auth/advanced/custom-auth-actions). |
| [server/email](server/email.md) | [Send emails](https://wasp.sh/docs/features/email) from your server code. |
| [server/jobs](server/jobs.md) | Your app's [Jobs](https://wasp.sh/docs/features/jobs), which you can submit from your server code. |
| [server/mcp](server/mcp.md) | Experimental. Server-side types for your app's [MCP server](https://wasp.sh/docs/advanced/mcp). |
| [server/operations](server/operations.md) | Server-side APIs for your [Queries](https://wasp.sh/docs/features/data/operations/queries) and [Actions](https://wasp.sh/docs/features/data/operations/actions): the types for implementing them, and the functions for calling them from other server code. |
| [server/webSocket](server/webSocket.md) | Types for implementing your app's [WebSocket](https://wasp.sh/docs/features/websockets) server with [Socket.IO](https://socket.io/docs/v4/server-api/). Only available if your app sets the [`webSocket`](../@wasp/spec.md#websocket-1) field of the app spec. |
| [test](test.md) | The helper for configuring [Vitest](https://vitest.dev/) to test your client code. The helpers you use inside your tests are in [`wasp/client/test`](client/test.md). |
