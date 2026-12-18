export type AuthorizeParams = {
  response_type?: string;
  client_id?: string;
  redirect_uri?: string;
  code_challenge?: string;
  code_challenge_method?: string;
  state?: string;
  scope?: string;
  resource?: string;
};

export type ScopeOption = {
  scope: string;
  label: string;
  description?: string;
  implies: string[];
};

export type AuthorizeRequest = {
  ok: true;
  clientId: string;
  clientName: string;
  clientHost: string;
  scopes: ScopeOption[];
  requestedScopes: string[];
  existingConnection: {
    scopes: string[];
  } | null;
};

export type AuthorizeErrorCode =
  | "invalid_request"
  | "unsupported_response_type"
  | "invalid_scope"
  | "invalid_target"
  | "access_denied";

export type RedirectableAuthorizeError = {
  ok: false;
  redirectTo: string;
  error: AuthorizeErrorCode;
  errorDescription: string;
};

export type AuthorizeDescribeResult =
  | AuthorizeRequest
  | RedirectableAuthorizeError;

export type ConnectionSummary = {
  clientId: string;
  clientName: string;
  clientHost: string;
  scopes: string[];
  requestedScopes: string[];
  createdAt: string;
  lastUsedAt: string | null;
};

export type ToolErrorCode =
  | "invalid_input"
  | "unauthorized"
  | "forbidden"
  | "not_found"
  | "conflict"
  | "rate_limited"
  | "internal"
  | "error";

export type ToolError = {
  code: ToolErrorCode;
  message: string;
  nextStep?: string;
};
