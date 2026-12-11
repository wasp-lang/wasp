import type { AuthUser } from '../../auth/index.js'

// PUBLIC API
/**
 * What an operation sees as `context.mcp` when it runs as an MCP tool: the
 * connection's granted scopes and which client it is. It's `undefined` on
 * calls from the web app.
 */
export type { McpCallContext } from '@wasp/lib-mcp/node'

// PRIVATE API (used in the server's MCP module)
/** What the built-in whoami tool says about the user: their ID and how they log in. */
export function describeUser(user: AuthUser): Record<string, unknown> {
  const identities = Object.fromEntries(
    Object.entries(user.identities)
      .filter(([, identity]) => identity)
      .map(([provider, identity]) => [provider, identity!.id]),
  )
  // JSON can't hold a BigInt id.
  const id = typeof user.id === 'bigint' ? String(user.id) : user.id
  return { id, identities }
}
