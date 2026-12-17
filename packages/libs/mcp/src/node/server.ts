import {
  createMcpHandler,
  isInputRequiredResult,
  McpServer,
  type AuthInfo,
  type CallToolResult,
  type InputRequiredResult,
  type ServerContext,
} from "@modelcontextprotocol/server";
import type { z } from "zod";
import { createWhoamiTool } from "./builtinTools/whoami";
import type { AnyMcpTool, McpLogEntry, McpPrincipal } from "./config";
import type { ConfirmationEnvelope, Confirmations } from "./confirmations";
import { normalizeToolError, toToolErrorResult } from "./errors";
import { createRateLimiter } from "./rateLimit";
import type { McpRuntimeBase, Runtime } from "./runtime";
import {
  createDestructiveOutputSchema,
  getStepUpScopes,
  getToolDescription,
  hasScope,
  isDestructiveTool,
  runTool,
} from "./tools";

export function createMcpEndpoint<User>(
  runtime: Runtime<User>,
  confirmations: Confirmations<User>,
) {
  const builtins: AnyMcpTool<User>[] = [];
  if (runtime.config.enableWhoamiTool ?? true) {
    builtins.push(createWhoamiTool(runtime));
  }
  const tools = [...builtins, ...runtime.tools.values()];
  // One HTTP request can carry a JSON-RPC batch of tool calls, so limit tool calls separately.
  const toolCallLimiter =
    runtime.rateLimit === false ? null : createRateLimiter(runtime.rateLimit);

  function buildServer(principal: McpPrincipal): McpServer {
    const server = new McpServer(
      {
        name: runtime.config.name,
        title: runtime.config.title,
        version: runtime.config.version ?? "1.0.0",
      },
      {
        instructions: runtime.config.instructions,
        requestState: { verify: confirmations.createVerifier(principal) },
        // Stateless servers cannot run legacy 2025-era input_required sessions, so older clients get the confirm link.
        inputRequired: { legacyShim: false },
      },
    );

    for (const tool of tools) {
      const insufficientScopeBehavior =
        tool.insufficientScope ?? runtime.insufficientScope;
      if (
        !hasScope(runtime, principal, tool.scope) &&
        insufficientScopeBehavior === "hide"
      ) {
        continue;
      }

      const isDestructive = isDestructiveTool(tool);
      const outputSchema: z.ZodType | undefined = isDestructive
        ? createDestructiveOutputSchema(tool.output)
        : tool.output;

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
          scopeChallenge: () =>
            tool.scope && !hasScope(runtime, principal, tool.scope)
              ? {
                  scopes: getStepUpScopes(runtime, principal, tool.scope),
                  errorDescription: `${tool.name} needs the ${tool.scope} permission`,
                }
              : undefined,
        },
        async (
          args: Record<string, unknown>,
          context: ServerContext,
        ): Promise<CallToolResult | InputRequiredResult> => {
          if (toolCallLimiter) {
            const rateLimitResult = await toolCallLimiter.consume(
              principal.connectionId,
            );
            if (rateLimitResult.status === "limited") {
              return toToolErrorResult({
                code: "rate_limited",
                message: "Too many tool calls.",
                nextStep: `Wait ${rateLimitResult.retryAfterSeconds} seconds, then call it again.`,
              });
            }
          }
          const startedAtMs = Date.now();
          let outcome: McpLogEntry["outcome"] = "error";
          try {
            if (isDestructive && principal.requireConfirmation) {
              const result =
                (await confirmations.resume(tool, principal, context)) ??
                (await confirmations.request(tool, args, principal, context));
              if (isInputRequiredResult(result)) {
                outcome = "confirmation_required";
                return result;
              }
              if ("error" in result) {
                return toToolErrorResult(result.error);
              }
              outcome =
                result.status === "confirmation_required"
                  ? "confirmation_required"
                  : "ok";
              return formatToolSuccess(result, outputSchema);
            }
            const result = await runTool(runtime, tool, args, principal);
            outcome = "ok";
            const payload = isDestructive
              ? ({
                  status: "completed",
                  result,
                } satisfies ConfirmationEnvelope)
              : result;
            return formatToolSuccess(payload, outputSchema);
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
        },
      );
    }
    return server;
  }

  return createMcpHandler(({ authInfo }) => {
    const principal = authInfo?.extra?.principal as McpPrincipal | undefined;
    if (!principal) {
      throw new Error(
        "MCP requests must be authenticated before they reach the handler.",
      );
    }
    return buildServer(principal);
  });
}

export function createAuthInfo(
  runtime: McpRuntimeBase,
  principal: McpPrincipal,
): AuthInfo {
  return {
    token: "",
    clientId: principal.clientId,
    scopes: principal.scopes,
    resourceMetadataUrl: runtime.urls.protectedResourceMetadata,
    extra: { principal },
  };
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
    return {
      ...((outputSchema || isPlainObject(validatedValue)) && {
        structuredContent:
          validatedValue as CallToolResult["structuredContent"],
      }),
      content: [{ type: "text", text: JSON.stringify(validatedValue) }],
    };
  } catch (e) {
    // The operation already ran, so instruct the agent not to retry it.
    console.error(e);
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
