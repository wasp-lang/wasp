import { createAppRouter, type CreateAppRouterOptions } from "./appEndpoints";
import type { McpServerConfig, McpServerTestHooks } from "./config";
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
  type McpLogEntry,
  type McpOperation,
  type McpOperationContext,
  type McpPrincipal,
  type McpServerConfig,
  type McpToolDefinition,
} from "./config";
export { McpToolError } from "./errors";
export type {
  ActiveConnectionRecord,
  AdvanceGenerationResult,
  ConnectionBase,
  ConnectionPatch,
  ConnectionRecord,
  ConnectionStore,
  CreateConnectionResult,
  McpStore,
  NewConnectionRecord,
  RevokedConnectionRecord,
} from "./store";

export function createWaspMcp<User>(
  config: McpServerConfig<User>,
  testHooks?: McpServerTestHooks,
) {
  const runtime = createMcpRuntime(config, testHooks);
  const mcpEndpoint = createMcpEndpoint(runtime);

  return {
    router: createMcpRouter(runtime, mcpEndpoint),
    createAppRouter: (options: CreateAppRouterOptions) =>
      createAppRouter(runtime, options),
  };
}

export type WaspMcp = ReturnType<typeof createWaspMcp>;
