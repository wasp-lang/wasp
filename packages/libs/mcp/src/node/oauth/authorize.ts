import { HttpError, stripTrailingSlash } from "@wasp/lib-sdk-core";
import { randomUUID } from "node:crypto";
import { expandScopes, normalizeScopes } from "../../scopes";
import type {
  AuthorizeDescribeResult,
  AuthorizeErrorCode,
  AuthorizeParams,
  RedirectableAuthorizeError,
} from "../../types";
import { asConnectionId, type ClientId, type UserId } from "../ids";
import type { McpRuntimeBase } from "../runtime";
import { MINUTE_MS } from "../time";
import { doesRedirectUriMatch, resolveClient } from "./cimd";
import { listScopeOptions } from "./connections";
import type { AuthCodePayload } from "./token";

export async function describeAuthorizeRequest(
  runtime: McpRuntimeBase,
  userId: UserId,
  params: AuthorizeParams,
): Promise<AuthorizeDescribeResult> {
  const validated = await validateAuthorizeRequest(runtime, params);
  if (!validated.ok) {
    return validated;
  }
  const connection = await runtime.connections.findActiveConnection(
    userId,
    validated.clientId,
  );
  return {
    ok: true,
    clientId: validated.clientId,
    clientName: validated.clientName,
    clientHost: validated.clientHost,
    scopes: listScopeOptions(runtime),
    requestedScopes: validated.requestedScopes,
    existingConnection: connection
      ? {
          scopes: connection.scopes,
          requireConfirmation: connection.requireConfirmation,
        }
      : null,
  };
}

export async function approveAuthorization(
  runtime: McpRuntimeBase,
  userId: UserId,
  input: {
    params: AuthorizeParams;
    scopes: string[];
    requireConfirmation: boolean;
  },
): Promise<{ redirectTo: string }> {
  const validated = await validateAuthorizeRequest(runtime, input.params);
  if (!validated.ok) {
    return { redirectTo: validated.redirectTo };
  }

  const scopes = expandScopes(runtime.scopes, input.scopes);
  const payload: AuthCodePayload = {
    connectionId: asConnectionId(randomUUID()),
    userId,
    clientId: validated.clientId,
    clientName: validated.clientName,
    redirectUri: validated.redirectUri,
    codeChallenge: validated.codeChallenge,
    scopes,
    requestedScopes: normalizeScopes(runtime.scopes, [
      ...validated.requestedScopes,
      ...scopes,
    ]),
    resource: validated.resource,
    requireConfirmation: input.requireConfirmation,
  };
  const codeTtlMs = MINUTE_MS;
  const code = await runtime.cipher.encryptToken(
    "code",
    payload,
    new Date(runtime.now().getTime() + codeTtlMs),
  );
  return {
    redirectTo: buildAuthorizeRedirectUrl(runtime, validated.redirectUri, {
      code,
      state: validated.state,
    }),
  };
}

export async function denyAuthorization(
  runtime: McpRuntimeBase,
  input: { params: AuthorizeParams },
): Promise<{ redirectTo: string }> {
  const validated = await validateAuthorizeRequest(runtime, input.params);
  if (!validated.ok) {
    return { redirectTo: validated.redirectTo };
  }
  return {
    redirectTo: buildAuthorizeRedirectUrl(runtime, validated.redirectUri, {
      error: "access_denied",
      error_description: "The user denied the request.",
      state: validated.state,
    }),
  };
}

type ValidAuthorizeRequest = {
  ok: true;
  clientId: ClientId;
  clientName: string;
  clientHost: string;
  redirectUri: string;
  codeChallenge: string;
  state?: string;
  resource: string;
  requestedScopes: string[];
};

type ValidateAuthorizeResult =
  | ValidAuthorizeRequest
  | RedirectableAuthorizeError;

const PKCE_CHALLENGE_PATTERN = /^[A-Za-z0-9_-]{43,128}$/;

async function validateAuthorizeRequest(
  runtime: McpRuntimeBase,
  params: AuthorizeParams,
): Promise<ValidateAuthorizeResult> {
  const { client, redirectUri } = await validateClientAndRedirectUri(
    runtime,
    params,
  );
  const createRedirectError = (
    error: AuthorizeErrorCode,
    errorDescription: string,
  ): RedirectableAuthorizeError => ({
    ok: false,
    error,
    errorDescription,
    redirectTo: buildAuthorizeRedirectUrl(runtime, redirectUri, {
      error,
      error_description: errorDescription,
      state: params.state,
    }),
  });

  if (params.response_type !== "code") {
    return createRedirectError(
      "unsupported_response_type",
      "Only response_type=code is supported.",
    );
  }

  const pkceResult = validatePkceParams(params);
  if (!pkceResult.ok) {
    return createRedirectError(pkceResult.error, pkceResult.errorDescription);
  }

  const parsedScopes = parseRequestedScopes(runtime, params.scope);
  if (!parsedScopes.ok) {
    return createRedirectError(
      "invalid_scope",
      `Unknown scope: ${parsedScopes.unknownScopes.join(", ")}.`,
    );
  }

  const resourceResult = validateTargetResource(runtime, params.resource);
  if (!resourceResult.ok) {
    return createRedirectError(
      resourceResult.error,
      resourceResult.errorDescription,
    );
  }

  return {
    ok: true,
    clientId: client.clientId,
    clientName: client.clientName,
    clientHost: client.clientHost,
    redirectUri,
    codeChallenge: pkceResult.codeChallenge,
    state: params.state,
    resource: resourceResult.resource,
    requestedScopes: parsedScopes.scopes,
  };
}

async function validateClientAndRedirectUri(
  runtime: McpRuntimeBase,
  params: AuthorizeParams,
) {
  // Per OAuth RFC 6749 section 4.1.2.1, never redirect when client_id or redirect_uri is invalid.
  if (!params.client_id) {
    throw new HttpError(400, "The request is missing client_id.");
  }
  const client = await resolveClient(runtime, params.client_id);
  if (!params.redirect_uri) {
    throw new HttpError(400, "The request is missing redirect_uri.");
  }
  if (!doesRedirectUriMatch(params.redirect_uri, client.redirectUris)) {
    throw new HttpError(
      400,
      "redirect_uri isn't one of the redirect URIs in the client's metadata document.",
    );
  }
  return { client, redirectUri: params.redirect_uri };
}

function validatePkceParams(
  params: AuthorizeParams,
):
  | { ok: true; codeChallenge: string }
  | { ok: false; error: AuthorizeErrorCode; errorDescription: string } {
  if (
    !params.code_challenge ||
    !PKCE_CHALLENGE_PATTERN.test(params.code_challenge)
  ) {
    return {
      ok: false,
      error: "invalid_request",
      errorDescription: "PKCE is required: send a code_challenge.",
    };
  }
  if (params.code_challenge_method !== "S256") {
    return {
      ok: false,
      error: "invalid_request",
      errorDescription: "code_challenge_method must be S256.",
    };
  }
  return { ok: true, codeChallenge: params.code_challenge };
}

function validateTargetResource(
  runtime: McpRuntimeBase,
  rawResource: string | undefined,
):
  | { ok: true; resource: string }
  | { ok: false; error: AuthorizeErrorCode; errorDescription: string } {
  const resource = rawResource
    ? stripTrailingSlash(rawResource)
    : runtime.urls.mcpResource;
  if (resource !== runtime.urls.mcpResource) {
    return {
      ok: false,
      error: "invalid_target",
      errorDescription: `resource must be ${runtime.urls.mcpResource}.`,
    };
  }
  return { ok: true, resource };
}

function parseRequestedScopes(
  runtime: McpRuntimeBase,
  rawScope: string | undefined,
): { ok: true; scopes: string[] } | { ok: false; unknownScopes: string[] } {
  const trimmed = rawScope?.trim();
  if (!trimmed) {
    return { ok: true, scopes: runtime.initialScopes };
  }
  const requested = trimmed.split(/\s+/);
  const unknownScopes = requested.filter((scope) => !(scope in runtime.scopes));
  if (unknownScopes.length > 0) {
    return { ok: false, unknownScopes };
  }
  return { ok: true, scopes: expandScopes(runtime.scopes, requested) };
}

function buildAuthorizeRedirectUrl(
  runtime: McpRuntimeBase,
  redirectUri: string,
  params: Record<string, string | undefined>,
): string {
  const url = new URL(redirectUri);
  // Per OAuth RFC 9207, include the issuer identifier to prevent mix-up attacks.
  for (const [key, value] of Object.entries({
    ...params,
    iss: stripTrailingSlash(runtime.urls.issuer.href),
  })) {
    if (value !== undefined) {
      url.searchParams.set(key, value);
    }
  }
  return url.toString();
}
