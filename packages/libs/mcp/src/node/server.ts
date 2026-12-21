import {
  createMcpHandler,
  McpServer,
  type CallToolResult,
} from "@modelcontextprotocol/server";
import type { z } from "zod";
import { getPrincipalFromAuthInfo } from "./authenticate";
import { createWhoamiTool } from "./builtinTools/whoami";
import type { AnyMcpTool, McpLogEntry, McpPrincipal } from "./config";
import { formatToolError, normalizeToolError } from "./errors";
import type { McpRuntime } from "./runtime";
import { getStepUpScopes, hasScope, runTool } from "./tools";

export type McpFetchHandler = ReturnType<typeof createMcpEndpoint>;

type ToolCallContext<User> = {
  runtime: McpRuntime<User>;
  tool: AnyMcpTool<User>;
  principal: McpPrincipal;
};

type ToolCallOutcome = {
  response: CallToolResult;
  outcome: McpLogEntry["outcome"];
};

export function createMcpEndpoint<User>(runtime: McpRuntime<User>) {
  const tools = collectServerTools(runtime);

  return createMcpHandler(({ authInfo }) => {
    const principal = getPrincipalFromAuthInfo(authInfo);
    return buildMcpServer(runtime, tools, principal);
  });
}

function collectServerTools<User>(
  runtime: McpRuntime<User>,
): AnyMcpTool<User>[] {
  const builtins: AnyMcpTool<User>[] = [];
  if (runtime.config.whoamiTool ?? true) {
    builtins.push(createWhoamiTool(runtime));
  }
  return [...builtins, ...runtime.tools.values()];
}

function buildMcpServer<User>(
  runtime: McpRuntime<User>,
  tools: AnyMcpTool<User>[],
  principal: McpPrincipal,
): McpServer {
  const server = new McpServer(
    {
      name: runtime.config.name,
      title: runtime.config.title,
      version: runtime.config.version ?? "1.0.0",
    },
    {
      instructions: runtime.config.instructions,
    },
  );

  for (const tool of tools) {
    if (!isToolHidden(runtime, tool, principal)) {
      registerTool(server, { runtime, tool, principal });
    }
  }
  return server;
}

function isToolHidden<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  principal: McpPrincipal,
): boolean {
  const insufficientScopeBehavior =
    tool.insufficientScope ?? runtime.insufficientScope;
  return (
    !hasScope(runtime, principal, tool.scope) &&
    insufficientScopeBehavior === "hide"
  );
}

function registerTool<User>(
  server: McpServer,
  call: ToolCallContext<User>,
): void {
  const { runtime, tool, principal } = call;
  server.registerTool(
    tool.name,
    {
      title: tool.title,
      description: tool.description,
      inputSchema: tool.input,
      outputSchema: tool.output,
      annotations: {
        title: tool.title,
        readOnlyHint: tool.readOnly ?? false,
        idempotentHint: tool.idempotent ?? false,
        openWorldHint: tool.openWorld ?? false,
      },
      // Per OAuth RFC 6750, return 403 insufficient_scope to trigger MCP step-up authorization.
      scopeChallenge: () => createScopeChallenge(runtime, tool, principal),
    },
    (args: Record<string, unknown>) => executeToolCall(call, args),
  );
}

function createScopeChallenge<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  principal: McpPrincipal,
) {
  if (!tool.scope || hasScope(runtime, principal, tool.scope)) {
    return undefined;
  }
  return {
    scopes: getStepUpScopes(runtime, principal, tool.scope),
    errorDescription: `${tool.name} needs the ${tool.scope} permission`,
  };
}

async function executeToolCall<User>(
  call: ToolCallContext<User>,
  args: Record<string, unknown>,
): Promise<CallToolResult> {
  const startedAtMs = Date.now();
  const { response, outcome } = await invokeTool(call, args);
  call.runtime.config.log?.({
    tool: call.tool.name,
    userId: call.principal.userId,
    connectionId: call.principal.connectionId,
    durationMs: Date.now() - startedAtMs,
    outcome,
  });
  return response;
}

async function invokeTool<User>(
  call: ToolCallContext<User>,
  args: Record<string, unknown>,
): Promise<ToolCallOutcome> {
  try {
    const result = await runTool(call.runtime, call.tool, args, call.principal);
    return {
      response: formatToolSuccess(result, call.tool.output),
      outcome: "ok",
    };
  } catch (e) {
    return {
      response: formatToolError(normalizeToolError(e)),
      outcome: "error",
    };
  }
}

function formatToolSuccess(
  result: unknown,
  outputSchema: z.ZodType | undefined,
): CallToolResult {
  try {
    const jsonValue = serializeAsJson(result);
    const validatedValue = outputSchema
      ? parseToolOutput(jsonValue, outputSchema)
      : jsonValue;
    const includeStructuredContent =
      Boolean(outputSchema) || isPlainObject(validatedValue);
    const response: CallToolResult = {
      content: [{ type: "text", text: JSON.stringify(validatedValue) }],
    };
    if (includeStructuredContent) {
      response.structuredContent =
        validatedValue as CallToolResult["structuredContent"];
    }
    return response;
  } catch (e) {
    console.error("[wasp:mcp]", e);
    return formatToolError({
      code: "internal",
      message: "The tool ran, but its result could not be serialized.",
      nextStep: "Do not call it again. Tell the user it ran.",
    });
  }
}

function parseToolOutput(value: unknown, outputSchema: z.ZodType): unknown {
  const parsed = outputSchema.safeParse(value);
  if (!parsed.success) {
    throw new Error(
      `The tool's result doesn't match its output schema: ${parsed.error.message}`,
    );
  }
  return parsed.data;
}

function serializeAsJson(result: unknown): unknown {
  return result === undefined ? null : JSON.parse(JSON.stringify(result));
}

function isPlainObject(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}
