// PUBLIC API
/**
 * What an operation sees as `context.mcp` when it runs as an MCP tool: the
 * connection's granted scopes and which client it is. It's `undefined` on
 * calls from the web app.
 */
export type { McpCallContext } from '@wasp/lib-mcp/node'
