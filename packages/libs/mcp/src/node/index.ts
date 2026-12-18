import { createAppRouter, type CreateAppRouterOptions } from "./appEndpoints";
import type { McpServerConfig, McpServerTestHooks } from "./config";
import { createConfirmations } from "./confirmations";
import { createMcpRouter } from "./router";
import { createMcpRuntime } from "./runtime";
import { createMcpEndpoint } from "./server";

export type { CreateAppRouterOptions } from "./appEndpoints";
export {
  defineMcpTool,
  defineMcpToolFor,
  type AnyMcpTool,
  type InsufficientScopeBehavior,
  type McpCallContext,
  type McpDescribeResult,
  type McpLogEntry,
  type McpOperation,
  type McpOperationContext,
  type McpPrincipal,
  type McpServerConfig,
  type McpToolDefinition,
} from "./config";
export { McpToolError } from "./errors";
export type { McpRateLimit } from "./rateLimit";
export type {
  ActiveConnectionRecord,
  AdvanceGenerationResult,
  ConnectionBase,
  ConnectionPatch,
  ConnectionRecord,
  ConnectionStore,
  CreateConnectionResult,
  DecidePendingActionResult,
  MarkPendingActionReportedResult,
  McpStore,
  NewConnectionRecord,
  NewPendingActionRecord,
  PendingActionRecord,
  PendingActionStore,
  RevokedConnectionRecord,
} from "./store";

export function createWaspMcp<User>(
  config: McpServerConfig<User>,
  testHooks?: McpServerTestHooks,
) {
  const runtime = createMcpRuntime(config, testHooks);
  const confirmations = createConfirmations(runtime);
  const mcpEndpoint = createMcpEndpoint(runtime, confirmations);

  return {
    router: createMcpRouter(runtime, mcpEndpoint),
    createAppRouter: (options: CreateAppRouterOptions) =>
      createAppRouter(runtime, confirmations, options),
  };
}

export type WaspMcp = ReturnType<typeof createWaspMcp>;
