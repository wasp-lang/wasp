export {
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
export type { ToolError, ToolErrorCode } from "./toolErrors";
