import { stripTrailingSlash } from "@wasp/lib-sdk-core";
import { z } from "zod";
import { createPkceChallenge } from "../crypto";
import { makeConnectionId, type ConnectionId } from "../ids";
import type { McpRuntimeBase } from "../runtime";
import { DAY_MS, HOUR_MS, SECOND_MS } from "../time";
import type { AccessTokenPayload, RefreshTokenPayload } from "./tokenCipher";

export const SUPPORTED_GRANT_TYPES = [
  "authorization_code",
  "refresh_token",
] as const;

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
      status: 400;
      body: { error: OAuthTokenErrorCode; error_description: string };
    };

const optionalNonEmptyString = z.string().min(1).optional();

const oauthGrantTypeSchema = z.object({
  grant_type: optionalNonEmptyString,
});

const authorizationCodeGrantSchema = z.object({
  code: z.string().min(1),
  redirect_uri: z.string().min(1),
  client_id: z.string().min(1),
  code_verifier: z.string().min(1),
  resource: optionalNonEmptyString,
});

const refreshTokenGrantSchema = z.object({
  refresh_token: z.string().min(1),
  client_id: optionalNonEmptyString,
  resource: optionalNonEmptyString,
});

const revokeTokenBodySchema = z.object({
  token: optionalNonEmptyString,
});

export async function exchangeToken(
  runtime: McpRuntimeBase,
  body: unknown,
): Promise<TokenResult> {
  const grantType = oauthGrantTypeSchema.safeParse(body).data?.grant_type;
  switch (grantType) {
    case "authorization_code":
      return exchangeAuthorizationCode(runtime, body);
    case "refresh_token":
      return exchangeRefreshToken(runtime, body);
    case undefined:
      return createOAuthError("invalid_request", "grant_type is required.");
    default:
      return createOAuthError(
        "unsupported_grant_type",
        `Supported grant types: ${SUPPORTED_GRANT_TYPES.join(", ")}.`,
      );
  }
}

export async function revokeToken(
  runtime: McpRuntimeBase,
  body: unknown,
): Promise<void> {
  const token = revokeTokenBodySchema.safeParse(body).data?.token;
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
  body: unknown,
): Promise<TokenResult> {
  const now = runtime.now();
  const parsed = authorizationCodeGrantSchema.safeParse(body);
  if (!parsed.success) {
    return createOAuthError(
      "invalid_request",
      "code, redirect_uri, client_id, and code_verifier are required.",
    );
  }
  const params = parsed.data;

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
    connectionId: makeConnectionId(createResult.connection.id),
    generation: createResult.connection.refreshGeneration,
    scopes: code.scopes,
    resource: code.resource,
    now,
  });
}

async function exchangeRefreshToken(
  runtime: McpRuntimeBase,
  body: unknown,
): Promise<TokenResult> {
  const now = runtime.now();
  const parsed = refreshTokenGrantSchema.safeParse(body);
  if (!parsed.success) {
    return createOAuthError("invalid_request", "refresh_token is required.");
  }
  const params = parsed.data;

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
    connectionId: makeConnectionId(connection.id),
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
): TokenResult {
  return {
    status: 400,
    body: { error, error_description: errorDescription },
  };
}

// Per OAuth RFC 8707, a token request may re-specify the resource, but only the one originally granted.
function doesResourceDiffer(
  requested: string | undefined,
  granted: string,
): boolean {
  if (!requested) {
    return false;
  }
  return stripTrailingSlash(requested) !== granted;
}
