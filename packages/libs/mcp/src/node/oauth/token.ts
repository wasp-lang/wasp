import { stripTrailingSlash } from "@wasp/lib-sdk-core";
import { createPkceChallenge } from "../crypto";
import {
  asConnectionId,
  type ClientId,
  type ConnectionId,
  type UserId,
} from "../ids";
import type { McpRuntimeBase } from "../runtime";
import { DAY_MS, HOUR_MS, SECOND_MS } from "../time";

export type AuthCodePayload = {
  connectionId: ConnectionId;
  userId: UserId;
  clientId: ClientId;
  clientName: string;
  redirectUri: string;
  codeChallenge: string;
  scopes: string[];
  requestedScopes: string[];
  resource: string;
  requireConfirmation: boolean;
};

export type AccessTokenPayload = {
  connectionId: ConnectionId;
  resource: string;
};

export type RefreshTokenPayload = {
  connectionId: ConnectionId;
  generation: number;
  resource: string;
};

export type OAuthTokenErrorCode =
  | "invalid_request"
  | "invalid_grant"
  | "unsupported_grant_type"
  | "invalid_target";

export type TokenResult =
  | {
      status: 200;
      body: {
        access_token: string;
        token_type: "Bearer";
        expires_in: number;
        refresh_token: string;
        scope: string;
      };
    }
  | {
      status: 400 | 401;
      body: { error: OAuthTokenErrorCode; error_description: string };
    };

export type OAuthParams = Record<string, string | undefined>;

export async function exchangeToken(
  runtime: McpRuntimeBase,
  params: OAuthParams,
): Promise<TokenResult> {
  switch (params.grant_type) {
    case "authorization_code":
      return exchangeAuthorizationCode(runtime, params);
    case "refresh_token":
      return exchangeRefreshToken(runtime, params);
    case undefined:
      return createOAuthError("invalid_request", "grant_type is required.");
    default:
      return createOAuthError(
        "unsupported_grant_type",
        "Supported grant types: authorization_code, refresh_token.",
      );
  }
}

// Per OAuth RFC 7009, revocation always succeeds so callers cannot probe whether a token is valid.
export async function revokeToken(
  runtime: McpRuntimeBase,
  token: string | undefined,
): Promise<void> {
  if (!token) {
    return;
  }
  const now = runtime.now();
  const payload =
    (await runtime.cipher.decryptToken("access", token, now)) ??
    (await runtime.cipher.decryptToken("refresh", token, now));
  if (payload) {
    await runtime.connections.revokeConnection(payload.connectionId, now);
  }
}

async function exchangeAuthorizationCode(
  runtime: McpRuntimeBase,
  params: OAuthParams,
): Promise<TokenResult> {
  const now = runtime.now();
  if (
    !params.code ||
    !params.redirect_uri ||
    !params.client_id ||
    !params.code_verifier
  ) {
    return createOAuthError(
      "invalid_request",
      "code, redirect_uri, client_id, and code_verifier are required.",
    );
  }

  const code = await runtime.cipher.decryptToken("code", params.code, now);
  if (!code) {
    return createOAuthError(
      "invalid_grant",
      "The authorization code is invalid or has expired.",
    );
  }
  if (code.clientId !== params.client_id) {
    return createOAuthError(
      "invalid_grant",
      "client_id doesn't match the authorization request.",
    );
  }
  if (code.redirectUri !== params.redirect_uri) {
    return createOAuthError(
      "invalid_grant",
      "redirect_uri doesn't match the authorization request.",
    );
  }
  // Verify PKCE before replay detection so an attacker without the verifier cannot revoke a victim's connection.
  if (createPkceChallenge(params.code_verifier) !== code.codeChallenge) {
    return createOAuthError("invalid_grant", "PKCE verification failed.");
  }
  if (doesResourceDiffer(params.resource, code.resource)) {
    return createOAuthError(
      "invalid_target",
      "An authorization code can only mint tokens for the resource it was issued for.",
    );
  }

  const createResult = await runtime.connections.createConnection({
    id: code.connectionId,
    userId: code.userId,
    clientId: code.clientId,
    clientName: code.clientName,
    scopes: code.scopes,
    requestedScopes: code.requestedScopes,
    requireConfirmation: code.requireConfirmation,
    createdAt: now,
  });
  if (createResult.status === "already_exists") {
    // Per OAuth RFC 6749 section 4.1.2, revoke the grant when an authorization code is replayed.
    await runtime.connections.revokeConnection(code.connectionId, now);
    return createOAuthError(
      "invalid_grant",
      "The authorization code was already used. The connection it created has been revoked.",
    );
  }

  return issueTokens(runtime, {
    connectionId: asConnectionId(createResult.connection.id),
    generation: createResult.connection.refreshGeneration,
    scopes: code.scopes,
    resource: code.resource,
    now,
  });
}

async function exchangeRefreshToken(
  runtime: McpRuntimeBase,
  params: OAuthParams,
): Promise<TokenResult> {
  const now = runtime.now();
  if (!params.refresh_token) {
    return createOAuthError("invalid_request", "refresh_token is required.");
  }

  const token = await runtime.cipher.decryptToken(
    "refresh",
    params.refresh_token,
    now,
  );
  if (!token) {
    return createOAuthError(
      "invalid_grant",
      "The refresh token is invalid or has expired.",
    );
  }

  const connection = await runtime.connections.getConnection(
    token.connectionId,
  );
  if (!connection || connection.revokedAt) {
    return createOAuthError("invalid_grant", "The connection was revoked.");
  }
  if (params.client_id && params.client_id !== connection.clientId) {
    return createOAuthError("invalid_grant", "client_id doesn't match.");
  }
  if (doesResourceDiffer(params.resource, token.resource)) {
    return createOAuthError(
      "invalid_target",
      "A refresh token can only mint tokens for its original resource.",
    );
  }

  const advanceResult = await runtime.connections.advanceGeneration(
    connection.id,
    token.generation,
  );
  if (advanceResult.status === "conflict") {
    // Per OAuth 2.0 Security Best Current Practice (RFC 9700), revoke the connection on refresh-token reuse.
    await runtime.connections.revokeConnection(connection.id, now);
    return createOAuthError(
      "invalid_grant",
      "The refresh token was already used. The connection has been revoked; authorize again.",
    );
  }

  return issueTokens(runtime, {
    connectionId: asConnectionId(connection.id),
    generation: advanceResult.generation,
    scopes: connection.scopes,
    resource: token.resource,
    now,
  });
}

async function issueTokens(
  runtime: McpRuntimeBase,
  grant: {
    connectionId: ConnectionId;
    generation: number;
    scopes: string[];
    resource: string;
    now: Date;
  },
): Promise<TokenResult> {
  const accessTokenTtlMs = HOUR_MS;
  const refreshTokenTtlMs = 30 * DAY_MS;
  const nowMs = grant.now.getTime();
  const accessPayload: AccessTokenPayload = {
    connectionId: grant.connectionId,
    resource: grant.resource,
  };
  const refreshPayload: RefreshTokenPayload = {
    connectionId: grant.connectionId,
    generation: grant.generation,
    resource: grant.resource,
  };

  const [accessToken, refreshToken] = await Promise.all([
    runtime.cipher.encryptToken(
      "access",
      accessPayload,
      new Date(nowMs + accessTokenTtlMs),
    ),
    runtime.cipher.encryptToken(
      "refresh",
      refreshPayload,
      new Date(nowMs + refreshTokenTtlMs),
    ),
  ]);

  return {
    status: 200,
    body: {
      access_token: accessToken,
      token_type: "Bearer",
      expires_in: Math.floor(accessTokenTtlMs / SECOND_MS),
      refresh_token: refreshToken,
      scope: grant.scopes.join(" "),
    },
  };
}

function createOAuthError(
  error: OAuthTokenErrorCode,
  errorDescription: string,
  status: 400 | 401 = 400,
): TokenResult {
  return {
    status,
    body: { error, error_description: errorDescription },
  };
}

// Per OAuth RFC 8707, a token request may re-specify the resource, but only the one originally granted.
function doesResourceDiffer(
  requested: string | undefined,
  granted: string,
): boolean {
  return Boolean(requested) && stripTrailingSlash(requested!) !== granted;
}
