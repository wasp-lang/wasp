export {
  capScopes,
  expandScopes,
  normalizeScopes,
  toggleScope,
  type ScopeDefinition,
  type ScopeDefinitions,
  type ScopeOption,
} from "./scopes";

export type {
  McpAppCall,
  McpAppEndpoint,
  McpAppEndpoints,
} from "./appEndpoints";
export type {
  AuthorizeDescribeResult,
  AuthorizeErrorCode,
  AuthorizeRedirect,
  AuthorizeRequest,
  RedirectableAuthorizeError,
} from "./authorize";
export type { ConnectionSummary } from "./connections";
export type {
  ActionDescription,
  JsonValue,
  PendingActionOutcome,
  PendingActionStatus,
  PendingActionSummary,
  PendingActionSummaryBase,
} from "./pendingActions";
export type { ToolError, ToolErrorCode } from "./toolErrors";
