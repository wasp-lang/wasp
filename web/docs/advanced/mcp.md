---
title: MCP server for agents
sidebar_label: MCP server
description: Let your users connect agents like Claude and ChatGPT to their account in your Wasp app. Wasp turns operations into MCP tools and runs the OAuth server they connect through.
---

import { CardLink } from '@site/src/components/CardLink';

# MCP server

:::caution Experimental
MCP support is experimental. Its API may change in future releases.
:::

The [Model Context Protocol (MCP)](https://modelcontextprotocol.io) is an open standard that lets AI agents (like Claude, ChatGPT, Cursor, or Claude Code) connect to external applications and call **tools** on a user's behalf.

With Wasp's built-in MCP support, you can expose your existing [operations](../features/data/operations/overview.md) as MCP tools so your users can connect their agents to their account in your app. Wasp handles the protocol and OAuth setup for you:

- An MCP endpoint at `<your server URL>/mcp`.
- An OAuth server with a consent screen in your app, so users can connect agents without copying API keys.
- Tools generated from your operations, running your existing operation code as the connected user.

## Setting it up

MCP requires [auth](../features/auth/overview.md) because every tool runs as a logged-in user.

### 1. Enable `app.mcp`

Add `mcp` to your app config and declare a route for the consent page:

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec";
import { ConnectPage } from "./src/mcp/ConnectPage" with { type: "ref" };

export default app({
  // ...
  auth: {
    userEntity: "User",
    methods: { usernameAndPassword: {} },
    onAuthFailedRedirectTo: "/login",
  },
  // highlight-start
  mcp: {
    instructions:
      "Tasks keeps the user's to-do list. Start with get_tasks to see what's open.",
    consentRoute: "McpConsentRoute",
  },
  // highlight-end
  spec: [
    route(
      "McpConsentRoute",
      "/connect",
      page(ConnectPage, { authRequired: true }),
    ),
    // ...
  ],
});
```

- `instructions` is sent to the model when an agent connects. Describe what your app does, how the tools fit together, and which tool the model should start with.
- `consentRoute` is the name of the route that renders the consent screen. Its page must have `authRequired: true`.
- `whoamiTool` (optional, defaults to `true`) adds a built-in `whoami` tool that tells agents whose account they are acting for.

### 2. Run a database migration

Wasp adds database tables to store MCP connections and pending approvals. Run a migration to create them:

```shell
wasp db migrate-dev
```

### 3. Add the consent page

Render `<McpConsentForm />` on the page configured in `consentRoute`:

```tsx title="src/mcp/ConnectPage.tsx"
import { McpConsentForm } from "wasp/client/mcp";

export function ConnectPage() {
  return <McpConsentForm />;
}
```

The consent screen shows which agent is requesting access and its domain, and lets the user allow or deny the connection. See [Customizing the UI](#customizing-the-ui) to style it or build your own.

### 4. Expose operations as tools

Add `expose.mcp` to the queries and actions an agent should be able to call:

```ts title="main.wasp.ts"
import { action, app, query } from "@wasp/spec";
import { createTask, getTasks } from "./src/tasks/operations" with { type: "ref" };
import {
  createTaskInput,
  getTasksInput,
  taskOut,
  tasksOut,
} from "./src/tasks/schemas" with { type: "ref" };

export default app({
  // ...
  spec: [
    // ...
    query(getTasks, {
      entities: ["Task"],
      expose: {
        mcp: {
          description:
            "Lists the user's tasks, newest first. Pass `done` to filter by status.",
          input: getTasksInput,
          output: tasksOut,
        },
      },
    }),
    action(createTask, {
      entities: ["Task"],
      expose: {
        mcp: {
          description:
            "Adds a task to the user's list and returns it. Use get_tasks to see existing tasks first.",
          input: createTaskInput,
          output: taskOut,
        },
      },
    }),
  ],
});
```

```ts title="src/tasks/schemas.ts"
import { z } from "zod";

export const getTasksInput = z.object({
  done: z.boolean().optional().describe("Only tasks with this status."),
});

export const createTaskInput = z.object({
  description: z.string().min(1).max(200).describe("What needs doing."),
});

export const taskOut = z.object({
  id: z.number(),
  description: z.string(),
  isDone: z.boolean(),
  createdAt: z.iso.datetime(),
});

export const tasksOut = z.object({ tasks: z.array(taskOut) });
```

You don't need to change your operation implementations. When an agent calls a tool, Wasp runs the same function your web app calls with `context.user` set to the connected user, so your existing authorization checks (such as `where: { userId: context.user.id }`) apply automatically.

The core `expose.mcp` options are:

- `description` (required): Tells the model what the tool does, what it returns, and when to use it.
- `input` (required): A `z.object()` schema used to validate tool arguments. Field descriptions added with `.describe()` are also shown to the model.
- `output`: A Zod schema describing the tool's return value.
- `name`: Overrides the tool name, which defaults to the operation name in `snake_case` (for example, `getTasks` becomes `get_tasks`).

Queries are automatically marked as read-only tools, while actions are not. See [`McpTool`](../api/@wasp/spec.md#mcptool) for all available options (such as `title`, `scope`, `idempotent`, `openWorld`, and `destructive`).

:::caution Use JSON types in tool schemas
MCP arguments and results are plain JSON. Use `z.iso.datetime()` instead of `z.date()`, and avoid types JSON can't represent (`bigint`, `Map`, or transforms in `output`). Wasp validates tool schemas at startup and reports an error if a schema contains unsupported types.
:::

:::caution Without `output`, the full return value is sent to the model
Tool results are serialized to JSON and sent to the model. If you provide an `output` schema, Wasp parses the return value with it so only the declared fields are sent. Without `output`, everything your operation returns is sent as-is (including every column of a raw database record). Only return fields the model should see.
:::

## Writing tools

### Operations only agents call

Some tools only make sense for agents, such as a search endpoint or a summary built for a model. Define them as regular operations and set `expose.client` to `false`. Wasp won't generate an HTTP route or a `wasp/client/operations` export for them, so only agents and your server code can call them (see [Keeping an operation on the server](../features/data/operations/overview.md#keeping-an-operation-on-the-server)):

```ts title="main.wasp.ts"
query(getTaskStats, {
  entities: ["Task"],
  expose: {
    client: false,
    mcp: {
      description: "Counts the user's open and done tasks.",
      input: getTaskStatsInput,
    },
  },
}),
```

### Knowing who's calling

When an operation runs as an MCP tool, `context.mcp` is populated. It is `undefined` when called from your web app:

```ts title="src/tasks/operations.ts"
import type { Task } from "wasp/entities";
import { HttpError } from "wasp/errors";
import type { CreateTask } from "wasp/server/operations";
import type { CreateTaskInput } from "./schemas";

export const createTask: CreateTask<CreateTaskInput, Task> = async (
  args,
  context,
) => {
  if (!context.user) throw new HttpError(401);

  const task = await context.entities.Task.create({
    data: { description: args.description, userId: context.user.id },
  });

  if (context.mcp) {
    console.log(`${context.mcp.connection.clientName} added task ${task.id}`);
  }

  return task;
};
```

`context.mcp` (typed as `McpCallContext` from `wasp/server/mcp`) contains `connection` (`id`, `clientId`, `clientName`, and `requireConfirmation`) and `scopes`, the list of [scopes](#scopes) granted to the connection.

### Errors

Throw `HttpError` as you normally would in an operation. Wasp maps common status codes to structured tool error codes:

| HTTP status | Tool error code |
| ----------- | --------------- |
| `400`, `422` | `invalid_input` |
| `401`       | `unauthorized`  |
| `403`       | `forbidden`     |
| `404`       | `not_found`     |
| `409`       | `conflict`      |
| `429`       | `rate_limited`  |

Other 4xx `HttpError` statuses return code `error` with their message passed through. Any 5xx or non-`HttpError` error becomes a generic `internal` error, with details logged on the server and never sent to the model.

To guide the model on how to recover, pass `nextStep` in the error's `data`:

```ts
throw new HttpError(404, `Task ${args.id} not found.`, {
  data: { nextStep: "Use get_tasks to find valid IDs." },
});
```

## Scopes

By default, a connected agent can call every exposed tool. To let users choose which capabilities to grant, declare **scopes** in `app.mcp` and assign a `scope` to each tool:

```ts title="main.wasp.ts"
mcp: {
  // ...
  // highlight-start
  scopes: {
    "tasks:read": { label: "View your tasks" },
    "tasks:write": {
      label: "Create and edit your tasks",
      implies: ["tasks:read"],
    },
  },
  // highlight-end
},
```

```ts title="main.wasp.ts"
query(getTasks, {
  entities: ["Task"],
  expose: {
    mcp: {
      // highlight-next-line
      scope: "tasks:read",
      description: "Lists the user's tasks, newest first.",
      input: getTasksInput,
    },
  },
}),
```

- Each scope appears as a checkbox on `<McpConsentForm />` (and can be adjusted later on `<McpConnections />`). Tools without a `scope` stay available to every connection.
- `implies` links dependent scopes (for example, `tasks:write` includes `tasks:read`).
- Calling a tool without its scope prompts the agent to request it (step-up authorization), or hides the tool when `insufficientScope` is set to `"hide"`.
- `initialScopes` limits which scopes agents request on first connect.

See [`McpScopesConfig`](../api/@wasp/spec.md#mcpscopesconfig) for all scope options.

### Checking scopes in operations

Inside an operation, `context.mcp.scopes` contains the granted scopes (including implied ones):

```ts title="src/tasks/operations.ts"
const canSeeNotes = !context.mcp || context.mcp.scopes.includes("notes:read");
```

## Confirming destructive actions

For irreversible actions like deleting data, set `destructive: true` on the tool and configure a `confirmRoute` in `app.mcp`. Each call will wait for the user's approval in your app before running:

```ts title="main.wasp.ts"
mcp: {
  // ...
  // highlight-next-line
  confirmRoute: "McpConfirmRoute",
},
spec: [
  route(
    "McpConfirmRoute",
    "/confirm",
    page(ConfirmPage, { authRequired: true }),
  ),
  action(deleteTask, {
    entities: ["Task"],
    expose: {
      mcp: {
        description: "Deletes one of the user's tasks permanently.",
        input: deleteTaskInput,
        // highlight-next-line
        destructive: true,
      },
    },
  }),
],
```

```tsx title="src/mcp/ConfirmPage.tsx"
import { McpConfirmAction } from "wasp/client/mcp";

export function ConfirmPage() {
  return <McpConfirmAction />;
}
```

When an agent calls a destructive tool, Wasp pauses the call and prompts the user to open your confirmation page (either directly via the agent or through a link). Approving runs the operation once and returns the result to the agent, denying cancels it, and unapproved requests expire after 15 minutes.

### Customizing the confirmation message

By default, the confirm page displays the tool's name and raw arguments. To show a human-readable summary instead, pass a `describe` function:

```ts title="main.wasp.ts"
import { describeDeleteTask } from "./src/tasks/describe" with { type: "ref" };

action(deleteTask, {
  entities: ["Task"],
  expose: {
    mcp: {
      description: "Deletes one of the user's tasks permanently.",
      input: deleteTaskInput,
      // highlight-next-line
      destructive: { describe: describeDeleteTask },
    },
  },
}),
```

```ts title="src/tasks/describe.ts"
import { prisma } from "wasp/server";
import type { McpDescribeFn } from "wasp/server/mcp";
import type { DeleteTaskInput } from "./schemas";

export const describeDeleteTask: McpDescribeFn<DeleteTaskInput> = async (
  { id },
  { user },
) => {
  const task = await prisma.task.findFirst({ where: { id, userId: user.id } });
  return {
    title: task ? `Delete the task "${task.description}"` : `Delete task ${id}`,
    details: "This can't be undone.",
  };
};
```

The `describe` function receives the tool's arguments and `{ user, mcp }`. Because it runs before the user approves the action, it should only read data and never cause side effects.

Users can choose per connection whether destructive calls require approval. Both the consent screen and `<McpConnections />` include an "Ask me before it does anything that can't be undone" toggle, which is enabled by default. When turned off, destructive tools run immediately.

Confirmation only applies to MCP tool calls. Calling the same operation from your web app runs it immediately.

## Letting users manage connections

`<McpConnections />` lists the user's connected agents with a button to disconnect each one, and displays the server URL so users can connect new agents. If your app declares [scopes](#scopes), users can also adjust what each agent is allowed to do. A disconnected agent loses access on its next request.

If a user connects the same agent from multiple devices, `<McpConnections />` groups them under a single entry and applies scope changes or disconnects to all of them.

```tsx title="src/mcp/ConnectionsPage.tsx"
import { McpConnections } from "wasp/client/mcp";

export function ConnectionsPage() {
  return <McpConnections />;
}
```

Render `<McpConnections />` on a page with `authRequired: true`. To build a custom connections UI, see [Building your own UI with hooks](#building-your-own-ui-with-hooks).

## Customizing the UI

### Styling the built-in components

All MCP components accept the same [`appearance`](../api/wasp/client/mcp.md#mcpcustomizationoptions) prop as the [Auth UI](../features/auth/ui.md) to match your app's colors and font sizes.

| Component              | Styling props                   |
| ---------------------- | ------------------------------- |
| `<McpConsentForm />`   | `appearance`, `logo`, `appName` |
| `<McpConnections />`   | `appearance`                    |
| `<McpConfirmAction />` | `appearance`, `logo`            |

### Building your own UI with hooks

Each component is backed by a hook in `wasp/client/mcp`:

| Page           | Component              | Hook                                  |
| -------------- | ---------------------- | ------------------------------------- |
| Consent        | `<McpConsentForm />`   | `useMcpConsent()`                     |
| Connections    | `<McpConnections />`   | `useMcpConnections()`, `mcpServerUrl` |
| Confirm action | `<McpConfirmAction />` | `useMcpConfirmAction()`               |

For example, here is a minimal custom consent page using `useMcpConsent`:

```tsx title="src/mcp/ConnectPage.tsx"
import { useMcpConsent } from "wasp/client/mcp";

export function ConnectPage() {
  const { request, isApproveReady, submission, approve, deny } =
    useMcpConsent();

  if (request.isLoading) return <p>Checking the request…</p>;
  if (request.isError) return <p>{request.error.message}</p>;

  const isSubmitting = submission.status === "submitting";

  return (
    <div>
      <h2>Connect {request.data.clientName}?</h2>
      <p>{request.data.clientHost}</p>
      {submission.status === "error" && <p>{submission.error.message}</p>}
      <button disabled={isSubmitting} onClick={deny}>
        Deny
      </button>
      <button disabled={isSubmitting || !isApproveReady} onClick={approve}>
        Allow
      </button>
    </div>
  );
}
```

Keep the Allow button disabled while `isApproveReady` is `false`. If your app uses [scopes](#scopes), use `selectedScopes` and `setSelectedScopes` to manage which scopes the user grants. See the [`wasp/client/mcp`](../api/wasp/client/mcp.md) API reference for all hook return fields.

## Rate limiting

By default, each connection is limited to 120 requests and 120 tool calls per minute. Requests over the limit receive a `429` response with a `Retry-After` header, and tool calls over the limit return a `rate_limited` error. You can customize the limit in `app.mcp`, or disable it with `rateLimit: false`:

```ts title="main.wasp.ts"
mcp: {
  // ...
  rateLimit: { maxRequests: 60, windowSeconds: 60 },
},
```

## Connecting an agent

`wasp dev` prints the MCP server URL (`http://localhost:3000/mcp` by default). To connect Claude Code to your app in development:

```shell
claude mcp add --transport http my-app http://localhost:3000/mcp
```

Claude Code opens your consent page in the browser. Click **Allow**, and the tools appear. If you weren't logged in, log in and connect again.

Web-based agents like claude.ai and ChatGPT connect from their own servers, so your app needs a public HTTPS URL (for example, through a tunnel). Start Wasp with `wasp dev --client-url <public-url>`, add the URL's domain to [`server.allowedHosts`](https://vite.dev/config/server-options#server-allowedhosts) in your `vite.config.ts`, and set a custom `MCP_SECRET` in `.env.server` instead of relying on the public development default.

In development, Wasp also accepts agents whose metadata is served from `localhost`, which is useful for testing. A deployed app only accepts `https` client metadata URLs on public hosts.

## Security

Treat every exposed tool like a public API endpoint: only expose operations agents need, validate inputs, and verify that `context.user` owns the requested data.

### Prompt injection

Tool results are read directly by the model, so untrusted text returned by a tool (such as comments, web pages, or emails) can trick the model into calling other tools. To reduce the risk:

- **Return minimal, structured data.** Prefer IDs, counts, and fields your app controls over raw external text.
- **Scope data to the connected user.** Never return another user's private content.
- **Guard sensitive actions.** Mark irreversible tools with `destructive: true`, and keep high-risk flows (like payments or account deletion) in your web app.

## Deploying

Set `MCP_SECRET` on your production server to a random string of at least 32 characters. Wasp uses it to sign and encrypt MCP OAuth codes and tokens, and the server will refuse to start without it in production (it has a default in development, and `wasp deploy` sets it automatically).

Changing `MCP_SECRET` signs out all connected agents, though their connection records remain and users can reconnect them.

If you use [`client.baseDir`](./client-customization/client-config.md#base-directory) (like `/my-app`), agents look for OAuth metadata outside of it, at `https://example.com/.well-known/oauth-authorization-server/my-app`. If a proxy forwards only `/my-app` to your app, make sure it forwards that path as well.

See the [MCP server env vars](./env-vars.md#mcp-server) section for details.

## Limitations

While MCP support is experimental:

- **Tools only.** MCP resources and prompts aren't supported.
- **In-memory rate limiting.** Rate limits are tracked per server instance, so running multiple instances multiplies the effective limit.
- **Logged-out users connect twice.** A user who isn't logged in when the consent or confirmation page opens is redirected to `onAuthSucceededRedirectTo` after logging in rather than back to the original URL. Their agent's first connection attempt fails, and connecting again (or reopening the confirmation link) succeeds.
- **No custom server middleware on `/mcp`.** `server.middlewareConfigFn` does not apply to the `/mcp` endpoint or its OAuth routes.

## API reference

<CardLink
  to="../api/@wasp/spec#mcp-2"
  kind="api"
  title="app.mcp"
  description="Configuration options for enabling MCP, scopes, confirmation routes, and rate limiting in main.wasp.ts."
/>

<CardLink
  to="../api/@wasp/spec#mcptool"
  kind="api"
  title="expose.mcp"
  description="Options for exposing queries and actions as MCP tools."
/>

<CardLink
  to="../api/wasp/client/mcp"
  kind="api"
  title="wasp/client/mcp"
  description="Components and hooks for MCP consent, connections, and destructive action confirmations."
/>

<CardLink
  to="../api/wasp/server/mcp"
  kind="api"
  title="wasp/server/mcp"
  description="Server-side types for MCP tool context and confirmation descriptions."
/>
