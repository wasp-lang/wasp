import type { McpDescribeResult, McpOperationContext } from '@wasp/lib-mcp/node'
import type { AuthUser } from '../../auth/index.js'

// PUBLIC API
/**
 * Context passed as `context.mcp` when an operation runs as an MCP tool: the
 * connection's granted scopes and client identity. Undefined when the operation
 * is called from the web app.
 */
export type { McpCallContext } from '@wasp/lib-mcp/node'

// PUBLIC API
/**
 * Writes what the confirm page shows for a destructive tool call, set with
 * `expose.mcp.destructive: { describe }`. Runs before the user approves, so it
 * should only read.
 */
export type McpDescribeFn<Args = unknown> = (
  args: Args,
  context: McpOperationContext<AuthUser>,
) => McpDescribeResult | Promise<McpDescribeResult>
