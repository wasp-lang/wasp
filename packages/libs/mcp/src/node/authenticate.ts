import type { McpPrincipal } from "./config";
import type { AccessTokenPayload } from "./oauth/token";
import type { McpRuntimeBase } from "./runtime";
import type { ConnectionRecord } from "./store";

export async function getPrincipalFromBearerToken(
  runtime: McpRuntimeBase,
  authorizationHeader: string | null | undefined,
): Promise<McpPrincipal | null> {
  const rawToken = parseBearerToken(authorizationHeader);
  if (!rawToken) {
    return null;
  }
  const token = await runtime.cipher.decryptToken<AccessTokenPayload>(
    "access",
    rawToken,
    runtime.now(),
  );
  if (!token || token.resource !== runtime.urls.mcpResource) {
    return null;
  }
  // Load the connection on every request so revocation takes effect immediately.
  const connection = await runtime.connections.getConnection(
    token.connectionId,
  );
  if (!connection || connection.revokedAt) {
    return null;
  }
  return createPrincipalFromConnection(connection);
}

function createPrincipalFromConnection(
  connection: ConnectionRecord,
): McpPrincipal {
  return {
    userId: connection.userId,
    connectionId: connection.id,
    clientId: connection.clientId,
    clientName: connection.clientName,
    scopes: connection.scopes,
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
