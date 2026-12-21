import type { AuthorizeDescribeResult, AuthorizeRedirect } from "./authorize";
import type { AuthorizeQueryBody } from "./node/appEndpointSchemas";

export type McpAppEndpoints = {
  "authorize/describe": {
    body: AuthorizeQueryBody;
    result: AuthorizeDescribeResult;
  };
  "authorize/approve": {
    body: AuthorizeQueryBody;
    result: AuthorizeRedirect;
  };
  "authorize/deny": {
    body: AuthorizeQueryBody;
    result: AuthorizeRedirect;
  };
};

export type McpAppEndpoint = keyof McpAppEndpoints;

export type McpAppCall = <Endpoint extends McpAppEndpoint>(
  endpoint: Endpoint,
  body: McpAppEndpoints[Endpoint]["body"],
) => Promise<McpAppEndpoints[Endpoint]["result"]>;
