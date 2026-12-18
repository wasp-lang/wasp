import { HttpError, stripTrailingSlash } from "@wasp/lib-sdk-core";
import { randomUUID } from "node:crypto";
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
import type { AuthCodePayload } from "./token";

export async function describeAuthorizeRequest(
  runtime: McpRuntimeBase,
  params: AuthorizeParams,
): Promise<AuthorizeDescribeResult> {
  const validated = await validateAuthorizeRequest(runtime, params);
  if (!validated.ok) {
    return validated;
  }
  return {
    ok: true,
    clientId: validated.clientId,
    clientName: validated.clientName,
    clientHost: validated.clientHost,
  };
}

export async function approveAuthorization(
  runtime: McpRuntimeBase,
  userId: UserId,
  input: { params: AuthorizeParams },
): Promise<{ redirectTo: string }> {
  const validated = await validateAuthorizeRequest(runtime, input.params);
  if (!validated.ok) {
    return { redirectTo: validated.redirectTo };
  }

  const payload: AuthCodePayload = {
    connectionId: asConnectionId(randomUUID()),
    userId,
    clientId: validated.clientId,
    clientName: validated.clientName,
    redirectUri: validated.redirectUri,
    codeChallenge: validated.codeChallenge,
    resource: validated.resource,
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

type ValidAuthorizeRequest = {
  ok: true;
  clientId: ClientId;
  clientName: string;
  clientHost: string;
  redirectUri: string;
  codeChallenge: string;
  state?: string;
  resource: string;
};

type ValidateAuthorizeResult =
  | ValidAuthorizeRequest
  | RedirectableAuthorizeError;

const PKCE_CHALLENGE_PATTERN = /^[A-Za-z0-9_-]{43,128}$/;

async function validateAuthorizeRequest(
  runtime: McpRuntimeBase,
  params: AuthorizeParams,
): Promise<ValidateAuthorizeResult> {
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

  const redirectUri = params.redirect_uri;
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
  if (
    !params.code_challenge ||
    !PKCE_CHALLENGE_PATTERN.test(params.code_challenge)
  ) {
    return createRedirectError(
      "invalid_request",
      "PKCE is required: send a code_challenge.",
    );
  }
  if (params.code_challenge_method !== "S256") {
    return createRedirectError(
      "invalid_request",
      "code_challenge_method must be S256.",
    );
  }

  const resource = params.resource
    ? stripTrailingSlash(params.resource)
    : runtime.urls.mcpResource;
  if (resource !== runtime.urls.mcpResource) {
    return createRedirectError(
      "invalid_target",
      `resource must be ${runtime.urls.mcpResource}.`,
    );
  }

  return {
    ok: true,
    clientId: client.clientId,
    clientName: client.clientName,
    clientHost: client.clientHost,
    redirectUri,
    codeChallenge: params.code_challenge,
    state: params.state,
    resource,
  };
}
