{{={= =}=}}
import type { McpAppCall } from '@wasp/lib-mcp'
import { createMcpComponents, createMcpHooks } from '@wasp/lib-mcp/browser'
import { api, handleApiError } from '../../api/index.js'
import { config, useApiUrl } from '../config.js'

// PUBLIC API
/** @experimental */
export const mcpServerUrl = `${config.apiUrl}/mcp`

// PUBLIC API
/** @experimental */
export function useMcpServerUrl(): string {
  return `${useApiUrl()}/mcp`
}

const callEndpoint: McpAppCall = async (endpoint, body) => {
  try {
    return await api.post(`{= mcpAppPath =}/${endpoint}`, { json: body }).json()
  } catch (e) {
    throw handleApiError(e)
  }
}

const mcpHooks = createMcpHooks({ callEndpoint })
const mcpComponents = createMcpComponents(mcpHooks, {
  defaultAppName: {=& appTitle =},
  useMcpServerUrl,
  hasDestructiveTools: {=# hasDestructiveTools =}true{=/ hasDestructiveTools =}{=^ hasDestructiveTools =}false{=/ hasDestructiveTools =},
})

// PUBLIC API
/** @experimental */
export const useMcpConsent = mcpHooks.useMcpConsent

// PUBLIC API
/** @experimental */
export const useMcpConnections = mcpHooks.useMcpConnections

// PUBLIC API
/** @experimental */
export const useMcpConfirmAction = mcpHooks.useMcpConfirmAction

// PUBLIC API
/** @experimental */
export const McpConsentForm = mcpComponents.McpConsentForm

// PUBLIC API
/** @experimental */
export const McpConnections = mcpComponents.McpConnections

// PUBLIC API
/** @experimental */
export const McpConfirmAction = mcpComponents.McpConfirmAction

// PUBLIC API
export type {
  McpConfirmActionState,
  McpConnectionsData,
  McpConnectionsState,
  McpConsentState,
  McpCustomizationOptions,
} from '@wasp/lib-mcp/browser'
