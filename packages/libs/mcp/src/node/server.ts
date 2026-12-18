import {
  createMcpHandler,
  McpServer,
  type CallToolResult,
} from "@modelcontextprotocol/server";
import type { z } from "zod";
import { getPrincipalFromAuthInfo } from "./authenticate";
import { createWhoamiTool } from "./builtinTools/whoami";
import type { AnyMcpTool, McpLogEntry, McpPrincipal } from "./config";
import { normalizeToolError, toToolErrorResult } from "./errors";
import type { McpRuntime } from "./runtime";
import { getStepUpScopes, hasScope, runTool } from "./tools";

export type McpFetchHandler = ReturnType<typeof createMcpEndpoint>;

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
      registerTool(server, runtime, tool, principal);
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
  tool: AnyMcpTool<User>,
  principal: McpPrincipal,
): void {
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
    (args: Record<string, unknown>) =>
      executeToolCall(runtime, tool, args, principal),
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
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  args: Record<string, unknown>,
  principal: McpPrincipal,
): Promise<CallToolResult> {
  const startedAtMs = Date.now();
  let outcome: McpLogEntry["outcome"] = "error";
  try {
    const result = await runTool(runtime, tool, args, principal);
    outcome = "ok";
    return formatToolSuccess(result, tool.output);
  } catch (e) {
    return toToolErrorResult(normalizeToolError(e));
  } finally {
    runtime.config.log?.({
      tool: tool.name,
      userId: principal.userId,
      connectionId: principal.connectionId,
      durationMs: Date.now() - startedAtMs,
      outcome,
    });
  }
}

function formatToolSuccess(
  result: unknown,
  outputSchema: z.ZodType | undefined,
): CallToolResult {
  try {
    const jsonValue = toJsonValue(result);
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
    return toToolErrorResult({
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

function toJsonValue(result: unknown): unknown {
  return result === undefined ? null : JSON.parse(JSON.stringify(result));
}

function isPlainObject(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}
