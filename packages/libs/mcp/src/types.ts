export type JsonValue =
  | string
  | number
  | boolean
  | null
  | JsonValue[]
  | { [key: string]: JsonValue };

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
    requireConfirmation: boolean;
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
  requireConfirmation: boolean;
  createdAt: string;
  lastUsedAt: string | null;
};

export type PendingActionStatus = "pending" | "approved" | "denied" | "expired";

export type ToolErrorCode =
  | "invalid_input"
  | "unauthorized"
  | "forbidden"
  | "not_found"
  | "conflict"
  | "rate_limited"
  | "unknown_outcome"
  | "internal"
  | "error";

export type ToolError = {
  code: ToolErrorCode;
  message: string;
  nextStep?: string;
};

export type PendingActionOutcome =
  | { ok: true; result: JsonValue }
  | { ok: false; error: ToolError };

type PendingActionSummaryBase = {
  id: string;
  toolName: string;
  toolTitle: string;
  summary: { title: string; details?: string };
  args: JsonValue;
  clientName: string;
  clientHost: string;
  expiresAt: string;
};

export type PendingActionSummary = PendingActionSummaryBase &
  (
    | { status: "pending" }
    | { status: "approved"; outcome: PendingActionOutcome | null }
    | { status: "denied" }
    | { status: "expired" }
  );
