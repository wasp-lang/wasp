// The endpoints the consent and connections pages call, in the
// user's session. The server serves them all through `mcp.user.handle`, and
// the browser components call them through an `McpAppCall`.
import type {
  AuthorizeRequestView,
  ConnectionView,
  RedirectableAuthorizeError,
  ScopeView,
} from "./views";

export type McpAppEndpoints = {
  /** `query` is the consent page's query string: the authorization request. */
  "authorize/describe": {
    body: { query: string };
    result: AuthorizeRequestView | RedirectableAuthorizeError;
  };
  "authorize/approve": {
    body: { query: string; scopes: string[] };
    result: { redirectTo: string };
  };
  "authorize/deny": {
    body: { query: string };
    result: { redirectTo: string };
  };
  "connections/list": {
    body: Record<string, never>;
    result: { connections: ConnectionView[]; scopes: ScopeView[] };
  };
  "connections/update": {
    body: {
      clientId: string;
      scopes?: string[];
    };
    result: ConnectionView;
  };
  "connections/revoke": {
    body: { clientId: string };
    result: Record<string, never>;
  };
};

export type McpAppEndpoint = keyof McpAppEndpoints;

/** POSTs `body` to the endpoint as the logged-in user and returns its result. */
export type McpAppCall = <E extends McpAppEndpoint>(
  endpoint: E,
  body: McpAppEndpoints[E]["body"],
) => Promise<McpAppEndpoints[E]["result"]>;
