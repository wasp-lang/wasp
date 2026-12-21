import type { AuthInfo } from "@modelcontextprotocol/server";
import type { McpPrincipal } from "./config";
import type { McpRuntimeBase } from "./runtime";
import type { ConnectionRecord } from "./store";
import { MINUTE_MS } from "./time";

export async function getPrincipalFromBearerToken(
  runtime: McpRuntimeBase,
  authorizationHeader: string | null | undefined,
): Promise<McpPrincipal | null> {
  const rawToken = parseBearerToken(authorizationHeader);
  if (!rawToken) {
    return null;
  }
  const now = runtime.now();
  const token = await runtime.cipher.decryptToken("access", rawToken, now);
  if (!token || token.resource !== runtime.urls.mcpResource) {
    return null;
  }
  // Load the connection on every request so revocation and scope edits take effect immediately.
  const connection = await runtime.connections.getConnection(
    token.connectionId,
  );
  if (!connection || connection.revokedAt) {
    return null;
  }

  const lastUsedThrottleMs = MINUTE_MS;
  if (
    !connection.lastUsedAt ||
    now.getTime() - connection.lastUsedAt.getTime() > lastUsedThrottleMs
  ) {
    // Fire and forget so usage tracking never delays or fails an MCP tool call.
    runtime.connections
      .updateConnection(connection.id, { lastUsedAt: now })
      .catch(() => {});
  }

  return createPrincipalFromConnection(connection);
}

export function createAuthInfo(
  runtime: McpRuntimeBase,
  principal: McpPrincipal,
): AuthInfo {
  return {
    token: "",
    clientId: principal.clientId,
    scopes: principal.scopes,
    resourceMetadataUrl: runtime.urls.protectedResourceMetadata,
    extra: { principal },
  };
}

export function getPrincipalFromAuthInfo(
  authInfo: AuthInfo | undefined,
): McpPrincipal {
  const principal = authInfo?.extra?.principal as McpPrincipal | undefined;
  if (!principal) {
    throw new Error(
      "MCP requests must be authenticated before they reach the handler.",
    );
  }
  return principal;
}

export function createPrincipalFromConnection(
  connection: ConnectionRecord,
): McpPrincipal {
  return {
    userId: connection.userId,
    connectionId: connection.id,
    clientId: connection.clientId,
    clientName: connection.clientName,
    scopes: connection.scopes,
    requireConfirmation: connection.requireConfirmation,
  };
}

function parseBearerToken(
  authorizationHeader: string | null | undefined,
): string | null {
  if (!authorizationHeader) {
    return null;
  }
  return /^Bearer\s+(\S+)\s*$/i.exec(authorizationHeader)?.[1] ?? null;
}
