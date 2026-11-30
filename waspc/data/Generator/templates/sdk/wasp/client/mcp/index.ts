{{={= =}=}}
import type { McpAppCall } from '@wasp/lib-mcp'
import { createMcpComponents } from '@wasp/lib-mcp/browser'
import { api, handleApiError } from '../../api/index.js'

const call: McpAppCall = async (endpoint, body) => {
  try {
    return await api.post(`/{= mcpAppRouteInRootRouter =}/${endpoint}`, { json: body }).json()
  } catch (e) {
    throw handleApiError(e)
  }
}

// PUBLIC API (experimental)
/**
 * - `McpConsentForm`: the consent screen, on the page `app.mcp.consentRoute` points to.
 *
 * It takes the same `logo` and `appearance` as the auth forms.
 */
export const { McpConsentForm } = createMcpComponents({ call })

// PUBLIC API (experimental)
export type { McpCustomizationOptions } from '@wasp/lib-mcp/browser'
