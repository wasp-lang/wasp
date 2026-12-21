/**
 * Experimental. Server-side types for your app's
 * [MCP server](https://wasp.sh/docs/advanced/mcp).
 *
 * Only available if your app enables `app.mcp`.
 *
 * @module
 */

import type {
  McpDescribeResult,
  McpOperationContext,
} from "@wasp/lib-mcp/node";
import type { AuthUser } from "../auth";

/**
 * Metadata about the active MCP connection and granted scopes, available on
 * `context.mcp` when an operation is invoked as an MCP tool.
 *
 * @experimental
 * @see [Knowing who's calling](https://wasp.sh/docs/advanced/mcp#knowing-whos-calling)
 */
export type { McpCallContext } from "@wasp/lib-mcp/node";

/**
 * Formats the title and details shown on the confirmation page for a
 * destructive tool call (configured via `expose.mcp.destructive`). Receives
 * the tool's arguments and `{ user, mcp }`. Because it runs before the user
 * approves the action, it should only read data and never cause side effects.
 *
 * @typeParam Args The type of the tool's arguments.
 *
 * @example
 * ```ts
 * import { prisma } from "wasp/server";
 * import type { McpDescribeFn } from "wasp/server/mcp";
 *
 * export const describeDeleteTask: McpDescribeFn<{ id: string }> = async (
 *   { id },
 *   { user },
 * ) => {
 *   const task = await prisma.task.findFirst({ where: { id, userId: user.id } });
 *   return {
 *     title: task ? `Delete the task "${task.description}"` : `Delete task ${id}`,
 *   };
 * };
 * ```
 *
 * @experimental
 * @see [Confirming destructive actions](https://wasp.sh/docs/advanced/mcp#confirming-destructive-actions)
 */
export type McpDescribeFn<Args = unknown> = (
  args: Args,
  context: McpOperationContext<AuthUser>,
) => McpDescribeResult | Promise<McpDescribeResult>;
