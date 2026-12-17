{{={= =}=}}
import type { McpAppCall } from '@wasp/lib-mcp'
import { createMcpComponents, createMcpHooks } from '@wasp/lib-mcp/browser'
import { api, handleApiError } from '../../api/index.js'

const callEndpoint: McpAppCall = async (endpoint, body) => {
  try {
    return await api.post(`/{= mcpAppRouteInRootRouter =}/${endpoint}`, { json: body }).json()
  } catch (e) {
    throw handleApiError(e)
  }
}

const mcpHooks = createMcpHooks({ callEndpoint })
const mcpComponents = createMcpComponents(mcpHooks, {
  defaultAppName: {=& appTitleLiteral =},
})

// PUBLIC API
/** @experimental */
export const useMcpConsent = mcpHooks.useMcpConsent

// PUBLIC API
/** @experimental */
export const McpConsentForm = mcpComponents.McpConsentForm

// PUBLIC API
export type { McpConsent, McpCustomizationOptions } from '@wasp/lib-mcp/browser'
