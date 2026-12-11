/**
 * Experimental. Types for operations that run as tools of your app's
 * [MCP server](https://wasp.sh/docs/advanced/mcp).
 *
 * Only available if your app sets `app.mcp`.
 *
 * @module
 */

import type {
  McpDescribeResult,
  McpOperationContext,
} from "@wasp/lib-mcp/node";
import type { AuthUser } from "../auth";

export type { McpCallContext } from "@wasp/lib-mcp/node";

/**
 * Writes what the confirm page shows for a destructive tool call, set with
 * `expose.mcp.destructive: { describe }`. It gets the call's arguments and
 * `{ user, mcp }`, and runs before the user approves, so it should only read.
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
 * @see [Confirming destructive actions](https://wasp.sh/docs/advanced/mcp#confirming-destructive-actions)
 */
export type McpDescribeFn<Args = unknown> = (
  args: Args,
  context: McpOperationContext<AuthUser>,
) => McpDescribeResult | Promise<McpDescribeResult>;
