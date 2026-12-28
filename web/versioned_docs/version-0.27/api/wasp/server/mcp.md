# wasp/server/mcp

Experimental. Server-side types for your app's
[MCP server](https://wasp.sh/docs/advanced/mcp).

Only available if your app enables `app.mcp`.

## Type Aliases

### McpCallContext {#mcpcallcontext}

> **McpCallContext** = `object`

Metadata about the active MCP connection and granted scopes, available on
`context.mcp` when an operation is invoked as an MCP tool.

#### Experimental

#### See

[Knowing who's calling](https://wasp.sh/docs/advanced/mcp#knowing-whos-calling)

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-connection"></a> `connection` | `object` |
| `connection.clientId` | `string` |
| `connection.clientName` | `string` |
| `connection.id` | `string` |
| `connection.requireConfirmation` | `boolean` |
| <a id="property-scopes"></a> `scopes` | `string`[] |

***

### McpDescribeFn {#mcpdescribefn}

> **McpDescribeFn**\<`Args`\> = (`args`, `context`) => [`McpDescribeResult`](#mcpdescriberesult) \| `Promise`\<[`McpDescribeResult`](#mcpdescriberesult)\>

Formats the title and details shown on the confirmation page for a
destructive tool call (configured via `expose.mcp.destructive`). Receives
the tool's arguments and `{ user, mcp }`. Because it runs before the user
approves the action, it should only read data and never cause side effects.

#### Type Parameters

##### Args {#args}

`Args` = `unknown`

The type of the tool's arguments.

#### Parameters

##### args

`Args`

##### context

[`McpOperationContext`](#mcpoperationcontext)\<[`AuthUser`](../auth.md#authuser)\>

#### Returns

[`McpDescribeResult`](#mcpdescriberesult) \| `Promise`\<[`McpDescribeResult`](#mcpdescriberesult)\>

#### Example

```ts
import { prisma } from "wasp/server";
import type { McpDescribeFn } from "wasp/server/mcp";

export const describeDeleteTask: McpDescribeFn<{ id: string }> = async (
  { id },
  { user },
) => {
  const task = await prisma.task.findFirst({ where: { id, userId: user.id } });
  return {
    title: task ? `Delete the task "${task.description}"` : `Delete task ${id}`,
  };
};
```

#### Experimental

#### See

[Confirming destructive actions](https://wasp.sh/docs/advanced/mcp#confirming-destructive-actions)

## Referenced Types

### ActionDescription {#actiondescription}

> **ActionDescription** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-details"></a> `details?` | `string` |
| <a id="property-title"></a> `title` | `string` |

***

### McpDescribeResult {#mcpdescriberesult}

> **McpDescribeResult** = [`ActionDescription`](#actiondescription)

***

### McpOperationContext {#mcpoperationcontext}

> **McpOperationContext**\<`User`\> = `object`

#### Type Parameters

##### User {#user}

`User` = `unknown`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-mcp"></a> `mcp` | [`McpCallContext`](#mcpcallcontext) |
| <a id="property-user"></a> `user` | `User` |
