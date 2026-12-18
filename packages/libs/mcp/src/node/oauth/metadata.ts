import { stripTrailingSlash } from "@wasp/lib-sdk-core";
import type { McpRuntimeBase } from "../runtime";

// Per OAuth RFC 9728, expose protected resource metadata for bearer-token discovery.
export function getProtectedResourceMetadata(runtime: McpRuntimeBase) {
  return {
    resource: runtime.urls.mcpResource,
    authorization_servers: [stripTrailingSlash(runtime.urls.issuer.href)],
    scopes_supported: runtime.initialScopes,
    bearer_methods_supported: ["header"],
    resource_name: `${runtime.title ?? runtime.name} MCP server`,
  };
}

// Per OAuth RFC 8414, expose authorization server metadata for MCP clients.
export function getAuthorizationServerMetadata(runtime: McpRuntimeBase) {
  return {
    issuer: stripTrailingSlash(runtime.urls.issuer.href),
    authorization_endpoint: runtime.urls.authorizationEndpoint,
    token_endpoint: runtime.urls.tokenEndpoint,
    revocation_endpoint: runtime.urls.revocationEndpoint,
    response_types_supported: ["code"],
    grant_types_supported: ["authorization_code", "refresh_token"],
    code_challenge_methods_supported: ["S256"],
    token_endpoint_auth_methods_supported: ["none"],
    revocation_endpoint_auth_methods_supported: ["none"],
    scopes_supported: Object.keys(runtime.scopes),
    client_id_metadata_document_supported: true,
    authorization_response_iss_parameter_supported: true,
  };
}
