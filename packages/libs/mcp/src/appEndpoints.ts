import type {
  ApproveAuthorizationBody,
  AuthorizeQueryBody,
} from "./node/appEndpointSchemas";
import type { AuthorizeDescribeResult } from "./types";

export type McpAppEndpoints = {
  "authorize/describe": {
    body: AuthorizeQueryBody;
    result: AuthorizeDescribeResult;
  };
  "authorize/approve": {
    body: ApproveAuthorizationBody;
    result: { redirectTo: string };
  };
  "authorize/deny": {
    body: AuthorizeQueryBody;
    result: { redirectTo: string };
  };
};

export type McpAppEndpoint = keyof McpAppEndpoints;

export type McpAppCall = <Endpoint extends McpAppEndpoint>(
  endpoint: Endpoint,
  body: McpAppEndpoints[Endpoint]["body"],
) => Promise<McpAppEndpoints[Endpoint]["result"]>;
