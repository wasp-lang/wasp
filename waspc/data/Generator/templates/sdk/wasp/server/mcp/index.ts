// PUBLIC API
/**
 * Context passed as `context.mcp` when an operation runs as an MCP tool: the
 * connection's granted scopes and client identity. Undefined when the operation
 * is called from the web app.
 */
export type { McpCallContext } from '@wasp/lib-mcp/node'
