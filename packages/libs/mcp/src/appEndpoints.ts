// The endpoints the consent page calls, in the
// user's session. The server serves them all through `mcp.user.handle`, and
// the browser components call them through an `McpAppCall`.
import type { AuthorizeRequestView, RedirectableAuthorizeError } from "./views";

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
};

export type McpAppEndpoint = keyof McpAppEndpoints;

/** POSTs `body` to the endpoint as the logged-in user and returns its result. */
export type McpAppCall = <E extends McpAppEndpoint>(
  endpoint: E,
  body: McpAppEndpoints[E]["body"],
) => Promise<McpAppEndpoints[E]["result"]>;
