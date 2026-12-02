{{={= =}=}}
import type { McpAppCall } from '@wasp/lib-mcp'
import { createMcpComponents, createMcpHooks } from '@wasp/lib-mcp/browser'
import { api, handleApiError } from '../../api/index.js'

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
 */
export const { useMcpConsent } = mcpHooks

// PUBLIC API (experimental)
/**
 * - `McpConsentForm`: the consent screen, on the page `app.mcp.consentRoute` points to.
 *
 * It takes the same `logo` and `appearance` as the auth forms.
 */
export const { McpConsentForm } = createMcpComponents(mcpHooks)

// PUBLIC API (experimental)
export type { McpConsent, McpCustomizationOptions } from '@wasp/lib-mcp/browser'
