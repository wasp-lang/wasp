import {
  createMcpHandler,
  isInputRequiredResult,
  McpServer,
  type CallToolResult,
  type InputRequiredResult,
  type ServerContext,
} from "@modelcontextprotocol/server";
import type { z } from "zod";
import { getPrincipalFromAuthInfo } from "./authenticate";
import { createWhoamiTool } from "./builtinTools/whoami";
import type { AnyMcpTool, McpLogEntry, McpPrincipal } from "./config";
import type { ConfirmationEnvelope, Confirmations } from "./confirmations";
import { formatToolError, normalizeToolError } from "./errors";
import { createOptionalRateLimiter, type RateLimiter } from "./rateLimit";
import type { McpRuntime } from "./runtime";
import {
  createDestructiveOutputSchema,
  getStepUpScopes,
  getToolDescription,
  hasScope,
  isDestructiveTool,
  runTool,
} from "./tools";

export type McpFetchHandler = ReturnType<typeof createMcpEndpoint>;

type ToolCallContext<User> = {
  runtime: McpRuntime<User>;
  confirmations: Confirmations<User>;
  tool: AnyMcpTool<User>;
  toolCallLimiter: RateLimiter | null;
  principal: McpPrincipal;
  isDestructive: boolean;
  outputSchema: z.ZodType | undefined;
};

type ToolCallOutcome = {
  response: CallToolResult | InputRequiredResult;
  outcome: McpLogEntry["outcome"];
};

export function createMcpEndpoint<User>(
  runtime: McpRuntime<User>,
  confirmations: Confirmations<User>,
) {
  const tools = collectServerTools(runtime);
  // One HTTP request can carry a JSON-RPC batch of tool calls, so limit tool calls separately.
  const toolCallLimiter = createOptionalRateLimiter(runtime.rateLimit);

  return createMcpHandler(({ authInfo }) => {
    const principal = getPrincipalFromAuthInfo(authInfo);
    return buildMcpServer(
      runtime,
      confirmations,
      tools,
      toolCallLimiter,
      principal,
    );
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
  confirmations: Confirmations<User>,
  tools: AnyMcpTool<User>[],
  toolCallLimiter: RateLimiter | null,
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
      requestState: {
        verify: confirmations.createRequestStateVerifier(principal),
      },
      // Stateless servers cannot run legacy 2025-era input_required sessions, so older clients get the confirm link.
      inputRequired: { legacyShim: false },
    },
  );

  for (const tool of tools) {
    if (!isToolHidden(runtime, tool, principal)) {
      registerTool(
        server,
        runtime,
        confirmations,
        tool,
        toolCallLimiter,
        principal,
      );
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
  runtime: McpRuntime<User>,
  confirmations: Confirmations<User>,
  tool: AnyMcpTool<User>,
  toolCallLimiter: RateLimiter | null,
  principal: McpPrincipal,
): void {
  const isDestructive = isDestructiveTool(tool);
  const outputSchema: z.ZodType | undefined = isDestructive
    ? createDestructiveOutputSchema(tool.output)
    : tool.output;
  const call: ToolCallContext<User> = {
    runtime,
    confirmations,
    tool,
    toolCallLimiter,
    principal,
    isDestructive,
    outputSchema,
  };

  server.registerTool(
    tool.name,
    {
      title: tool.title,
      description: getToolDescription(tool),
      inputSchema: tool.input,
      outputSchema,
      annotations: {
        title: tool.title,
        readOnlyHint: tool.readOnly ?? false,
        destructiveHint: isDestructive || (tool.destructiveHint ?? false),
        idempotentHint: tool.idempotent ?? false,
        openWorldHint: tool.openWorld ?? false,
      },
      // Per OAuth RFC 6750, return 403 insufficient_scope to trigger MCP step-up authorization.
      scopeChallenge: () => createScopeChallenge(runtime, tool, principal),
    },
    (args: Record<string, unknown>, serverContext: ServerContext) =>
      executeToolCall(call, args, serverContext),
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
  serverContext: ServerContext,
): Promise<CallToolResult | InputRequiredResult> {
  const rateLimitError = await checkToolCallRateLimit(
    call.toolCallLimiter,
    call.principal.connectionId,
  );
  if (rateLimitError) {
    return rateLimitError;
  }

  const startedAtMs = Date.now();
  const { response, outcome } = await invokeTool(call, args, serverContext);
  call.runtime.config.log?.({
    tool: call.tool.name,
    userId: call.principal.userId,
    connectionId: call.principal.connectionId,
    durationMs: Date.now() - startedAtMs,
    outcome,
  });
  return response;
}

async function checkToolCallRateLimit(
  toolCallLimiter: RateLimiter | null,
  connectionId: string,
): Promise<CallToolResult | null> {
  if (!toolCallLimiter) {
    return null;
  }
  const rateLimitResult = await toolCallLimiter.consume(connectionId);
  if (rateLimitResult.status !== "limited") {
    return null;
  }
  return formatToolError({
    code: "rate_limited",
    message: "Too many tool calls.",
    nextStep: `Wait ${rateLimitResult.retryAfterSeconds} seconds, then call it again.`,
  });
}

async function invokeTool<User>(
  call: ToolCallContext<User>,
  args: Record<string, unknown>,
  serverContext: ServerContext,
): Promise<ToolCallOutcome> {
  try {
    if (call.isDestructive && call.principal.requireConfirmation) {
      return await invokeConfirmedTool(call, args, serverContext);
    }
    return await invokeDirectTool(call, args);
  } catch (e) {
    return {
      response: formatToolError(normalizeToolError(e)),
      outcome: "error",
    };
  }
}

async function invokeConfirmedTool<User>(
  call: ToolCallContext<User>,
  args: Record<string, unknown>,
  serverContext: ServerContext,
): Promise<ToolCallOutcome> {
  const result =
    (await call.confirmations.resumeConfirmation(
      call.tool,
      call.principal,
      serverContext,
    )) ??
    (await call.confirmations.requestConfirmation(
      call.tool,
      args,
      call.principal,
      serverContext,
    ));

  if (isInputRequiredResult(result)) {
    return { response: result, outcome: "confirmation_required" };
  }
  if ("error" in result) {
    return { response: formatToolError(result.error), outcome: "error" };
  }
  return {
    response: formatToolSuccess(result, call.outputSchema),
    outcome:
      result.status === "confirmation_required"
        ? "confirmation_required"
        : "ok",
  };
}

async function invokeDirectTool<User>(
  call: ToolCallContext<User>,
  args: Record<string, unknown>,
): Promise<ToolCallOutcome> {
  const result = await runTool(call.runtime, call.tool, args, call.principal);
  const payload = call.isDestructive
    ? ({
        status: "completed",
        result,
      } satisfies ConfirmationEnvelope)
    : result;
  return {
    response: formatToolSuccess(payload, call.outputSchema),
    outcome: "ok",
  };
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
