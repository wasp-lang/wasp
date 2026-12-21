import { HttpError, stripTrailingSlash } from "@wasp/lib-sdk-core";
import { randomUUID } from "node:crypto";
import type {
  AuthorizeDescribeResult,
  AuthorizeErrorCode,
  AuthorizeRedirect,
  RedirectableAuthorizeError,
} from "../../authorize";
import { expandScopes, normalizeScopes } from "../../scopes";
import { makeConnectionId, type ClientId, type UserId } from "../ids";
import type { McpRuntimeBase } from "../runtime";
import { MINUTE_MS } from "../time";
import { doesRedirectUriMatch, resolveClient } from "./cimd";
import { listScopeOptions } from "./connections";
import type { AuthCodePayload } from "./tokenCipher";

const AUTHORIZE_PARAM_KEYS = [
  "response_type",
  "client_id",
  "redirect_uri",
  "code_challenge",
  "code_challenge_method",
  "state",
  "scope",
  "resource",
] as const;

export type AuthorizeParams = Partial<
  Record<(typeof AUTHORIZE_PARAM_KEYS)[number], string>
>;

export function parseAuthorizeParams(search: string): AuthorizeParams {
  const searchParams = new URLSearchParams(search);
  const params: AuthorizeParams = {};
  for (const key of AUTHORIZE_PARAM_KEYS) {
    const value = searchParams.get(key);
    if (value !== null) {
      params[key] = value;
    }
  }
  return params;
}

export async function describeAuthorizeRequest(
  runtime: McpRuntimeBase,
  userId: UserId,
  params: AuthorizeParams,
): Promise<AuthorizeDescribeResult> {
  const validationResult = await validateAuthorizeRequest(runtime, params);
  if (!validationResult.ok) {
    return validationResult;
  }
  const connection = await runtime.connections.findActiveConnection(
    userId,
    validationResult.clientId,
  );
  return {
    ok: true,
    clientId: validationResult.clientId,
    clientName: validationResult.clientName,
    clientHost: validationResult.clientHost,
    scopes: listScopeOptions(runtime),
    requestedScopes: validationResult.requestedScopes,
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
): Promise<AuthorizeRedirect> {
  const validationResult = await validateAuthorizeRequest(
    runtime,
    input.params,
  );
  if (!validationResult.ok) {
    return { redirectTo: validationResult.redirectTo };
  }

  const scopes = expandScopes(runtime.scopes, input.scopes);
  const payload: AuthCodePayload = {
    connectionId: makeConnectionId(randomUUID()),
    userId,
    clientId: validationResult.clientId,
    clientName: validationResult.clientName,
    redirectUri: validationResult.redirectUri,
    codeChallenge: validationResult.codeChallenge,
    scopes,
    requestedScopes: normalizeScopes(runtime.scopes, [
      ...validationResult.requestedScopes,
      ...scopes,
    ]),
    resource: validationResult.resource,
    requireConfirmation: input.requireConfirmation,
  };
  const codeTtlMs = MINUTE_MS;
  const code = await runtime.cipher.encryptToken(
    "code",
    payload,
    new Date(runtime.now().getTime() + codeTtlMs),
  );
  return {
    redirectTo: buildAuthorizeRedirectUrl(
      runtime,
      validationResult.redirectUri,
      {
        code,
        state: validationResult.state,
      },
    ),
  };
}

export async function denyAuthorization(
  runtime: McpRuntimeBase,
  input: { params: AuthorizeParams },
): Promise<AuthorizeRedirect> {
  const validationResult = await validateAuthorizeRequest(
    runtime,
    input.params,
  );
  if (!validationResult.ok) {
    return { redirectTo: validationResult.redirectTo };
  }
  return {
    redirectTo: buildAuthorizeRedirectUrl(
      runtime,
      validationResult.redirectUri,
      {
        error: "access_denied",
        error_description: "The user denied the request.",
        state: validationResult.state,
      },
    ),
  };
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
    iss: runtime.urls.issuerUrl,
  })) {
    if (value !== undefined) {
      url.searchParams.set(key, value);
    }
  }
  return url.toString();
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

type AuthorizeValidationError = {
  ok: false;
  error: AuthorizeErrorCode;
  errorDescription: string;
};

function validatePkceParams(
  params: AuthorizeParams,
): { ok: true; codeChallenge: string } | AuthorizeValidationError {
  const pkceChallengePattern = /^[A-Za-z0-9_-]{43,128}$/;
  if (
    !params.code_challenge ||
    !pkceChallengePattern.test(params.code_challenge)
  ) {
    return {
      ok: false,
      error: "invalid_request",
      errorDescription:
        "PKCE is required: send a valid code_challenge (43-128 base64url characters).",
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
): { ok: true; resource: string } | AuthorizeValidationError {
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
