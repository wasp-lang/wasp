{{={= =}=}}
import type { McpAppCall } from '@wasp/lib-mcp'
import { createMcpComponents, createMcpHooks } from '@wasp/lib-mcp/browser'
import { api, handleApiError } from '../../api/index.js'
import { config } from '../config.js'

// PUBLIC API (experimental)
/** The URL users add to their agent to connect it to this app. */
export const mcpServerUrl = `${config.apiUrl}/mcp`

const call: McpAppCall = async (endpoint, body) => {
  try {
    return await api.post(`/{= mcpAppRouteInRootRouter =}/${endpoint}`, { json: body }).json()
  } catch (e) {
    throw handleApiError(e)
  }
}

const mcpHooks = createMcpHooks({ call })

// PUBLIC API (experimental)
/**
 * - `useMcpConsent`: the consent logic, to build your own consent page.
 * - `useMcpConnections`: the connections logic, to build your own connections page.
 * - `useMcpConfirmAction`: the approval logic, to build your own confirm page.
 */
export const { useMcpConsent, useMcpConnections, useMcpConfirmAction } = mcpHooks

// PUBLIC API (experimental)
/**
 * - `McpConsentForm`: the consent screen, on the page `app.mcp.consentRoute` points to.
 * - `McpConnections`: the user's connected agents, and the URL to connect one.
 * - `McpConfirmAction`: approving a destructive tool call, on the page
 *   `app.mcp.confirmRoute` points to.
 *
 * They take the same `logo` and `appearance` as the auth forms.
 */
export const { McpConsentForm, McpConnections, McpConfirmAction } = createMcpComponents({
  ...mcpHooks,
  mcpServerUrl,
  hasDestructiveTools: {= hasDestructiveTools =},
})

// PUBLIC API (experimental)
export type {
  McpConfirmActionState,
  McpConnectionsState,
  McpConsent,
  McpCustomizationOptions,
} from '@wasp/lib-mcp/browser'
