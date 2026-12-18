import type { McpRuntimeBase } from "../runtime";
import { SUPPORTED_GRANT_TYPES } from "./token";

// OAuth RFC 9728.
export function getProtectedResourceMetadata(runtime: McpRuntimeBase) {
  return {
    resource: runtime.urls.mcpResource,
    authorization_servers: [runtime.urls.issuerUrl],
    scopes_supported: runtime.initialScopes,
    bearer_methods_supported: ["header"],
    resource_name: `${runtime.appLabel} MCP server`,
  };
}

// OAuth RFC 8414.
export function getAuthorizationServerMetadata(runtime: McpRuntimeBase) {
  return {
    issuer: runtime.urls.issuerUrl,
    authorization_endpoint: runtime.urls.authorizationEndpoint,
    token_endpoint: runtime.urls.tokenEndpoint,
    revocation_endpoint: runtime.urls.revocationEndpoint,
    response_types_supported: ["code"],
    grant_types_supported: [...SUPPORTED_GRANT_TYPES],
    code_challenge_methods_supported: ["S256"],
    token_endpoint_auth_methods_supported: ["none"],
    revocation_endpoint_auth_methods_supported: ["none"],
    scopes_supported: Object.keys(runtime.scopes),
    client_id_metadata_document_supported: true,
    authorization_response_iss_parameter_supported: true,
  };
}
