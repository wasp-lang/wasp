{{={= =}=}}
import { HttpError } from '@wasp/lib-sdk-core'
import { config } from '../../index.js'
import {
  getOAuthLoginUrlOnMainAddress,
  reportUnexpectedServerError,
} from "@wasp/lib-server";
import type { Request } from "express";

// PRIVATE API (server)
export const loginPath = '{= serverOAuthLoginHandlerPath =}'

// PRIVATE API (server)
export const exchangeCodeForTokenPath = '{= serverExchangeCodeForTokenHandlerPath =}'

// PRIVATE API (server)
export const callbackPath = '{= serverOAuthCallbackHandlerPath =}'

const clientOAuthCallbackPath = '{= clientOAuthCallbackPath =}'

// PRIVATE API (server)
export function getRedirectUriForOneTimeCode(oneTimeCode: string): URL {
  return new URL(`${config.frontendUrl}${clientOAuthCallbackPath}#${oneTimeCode}`);
}

// PRIVATE API (server)
export function handleOAuthErrorAndGetRedirectUri(error: unknown): URL {
  const isUnexpected = !(error instanceof HttpError) || error.status >= 500;
  if (isUnexpected) {
    void reportUnexpectedServerError(error, { source: "oauth" });
  }
  if (error instanceof HttpError) {
    const errorMessage = typeof error.data?.message === "string"
      ? `${error.message}: ${error.data.message}`
      : error.message;
    return getRedirectUriForError(errorMessage)
  }
  return getRedirectUriForError("An unknown error occurred while trying to log in with the OAuth provider.");
}

// PRIVATE API (SDK)
export function getRedirectUriForCallback(providerName: string): URL {
  return new URL(`${config.serverUrl}{= authPath =}/${providerName}/${callbackPath}`);
}

// PRIVATE API (server)
export function getLoginUrlIfOnOtherAddress(
  req: Request,
  providerName: string,
): URL | undefined {
  return getOAuthLoginUrlOnMainAddress(
    req,
    new URL(`${config.serverUrl}{= authPath =}/${providerName}/${loginPath}`),
  );
}

function getRedirectUriForError(error: string): URL {
  const url = new URL(`${config.frontendUrl}${clientOAuthCallbackPath}`);
  url.searchParams.set("error", error);
  return url;
}
