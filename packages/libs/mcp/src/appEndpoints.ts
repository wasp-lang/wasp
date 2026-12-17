import type {
  ActionIdBody,
  ApproveAuthorizationBody,
  AuthorizeQueryBody,
  RevokeConnectionBody,
  UpdateConnectionBody,
} from "./node/appEndpointSchemas";
import type {
  AuthorizeDescribeResult,
  ConnectionSummary,
  PendingActionSummary,
  ScopeOption,
} from "./types";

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
  "connections/list": {
    body: Record<string, never>;
    result: { connections: ConnectionSummary[]; scopes: ScopeOption[] };
  };
  "connections/update": {
    body: UpdateConnectionBody;
    result: ConnectionSummary;
  };
  "connections/revoke": {
    body: RevokeConnectionBody;
    result: Record<string, never>;
  };
  "actions/get": {
    body: ActionIdBody;
    result: PendingActionSummary;
  };
  "actions/approve": {
    body: ActionIdBody;
    result: PendingActionSummary;
  };
  "actions/deny": {
    body: ActionIdBody;
    result: PendingActionSummary;
  };
};

export type McpAppEndpoint = keyof McpAppEndpoints;

export type McpAppCall = <Endpoint extends McpAppEndpoint>(
  endpoint: Endpoint,
  body: McpAppEndpoints[Endpoint]["body"],
) => Promise<McpAppEndpoints[Endpoint]["result"]>;
