import type { ScopeOption } from "./scopes";

export type AuthorizeDescribeResult =
  | AuthorizeRequest
  | RedirectableAuthorizeError;

export type AuthorizeRequest = {
  ok: true;
  clientId: string;
  clientName: string;
  clientHost: string;
  scopes: ScopeOption[];
  requestedScopes: string[];
  existingConnection: {
    scopes: string[];
    requireConfirmation: boolean;
  } | null;
};

export type RedirectableAuthorizeError = {
  ok: false;
  redirectTo: string;
  error: AuthorizeErrorCode;
  errorDescription: string;
};

export type AuthorizeRedirect = {
  redirectTo: string;
};

export type AuthorizeErrorCode =
  | "invalid_request"
  | "unsupported_response_type"
  | "invalid_scope"
  | "invalid_target"
  | "access_denied";
