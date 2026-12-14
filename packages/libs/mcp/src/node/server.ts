// The MCP endpoint. Stateless: a fresh server is built for each request's
// principal, so any instance can answer any request, including a 2026-07-28
// retry. One handler serves both protocol eras.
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
import type { AnyMcpTool, McpLogEntry, McpPrincipal } from "./config";
import type { ConfirmationEnvelope, Confirmations } from "./confirmations";
import { toolErrorResult, toToolError } from "./errors";
import { createRateLimiter } from "./rateLimit";
import type { Runtime } from "./runtime";
import {
  DESTRUCTIVE_DESCRIPTION_SUFFIX,
  destructiveOutput,
  hasScope,
  isDestructive,
  runTool,
  stepUpScopes,
  whoamiTool,
} from "./tools";

const isPlainObject = (value: unknown): value is Record<string, unknown> =>
  typeof value === "object" && value !== null && !Array.isArray(value);

/** The result as the model reads it: plain JSON, and `null` for nothing. */
function toJsonValue(result: unknown): unknown {
  return result === undefined ? null : JSON.parse(JSON.stringify(result));
}

/** Only what the tool's output schema describes reaches the model. */
function parseOutput(value: unknown, output: z.ZodType): unknown {
  const parsed = output.safeParse(value);
  if (!parsed.success)
    // A plain Error: a mismatch is the app's bug, not the agent's input.
    throw new Error(
      `The tool's result doesn't match its output schema: ${parsed.error.message}`,
    );
  return parsed.data;
}

/**
 * A tool's result as MCP content, the same value in structured and text form.
 * A tool with an output schema must return structured content, even an array
 * or nothing (the SDK adapts non-objects for older clients).
 */
function success(
  result: unknown,
  output: z.ZodType | undefined,
): CallToolResult {
  try {
    const json = toJsonValue(result);
    const value = output ? parseOutput(json, output) : json;
    return {
      ...((output || isPlainObject(value)) && {
        structuredContent: value as CallToolResult["structuredContent"],
      }),
      content: [{ type: "text", text: JSON.stringify(value) }],
    };
  } catch (e) {
    // The tool already ran, so the usual "try again" would repeat it.
    console.error(e);
    return toolErrorResult({
      code: "internal",
      message: "The tool ran, but its result can't be sent.",
      nextStep: "Don't call it again. Tell the user it ran.",
    });
  }
}

export function authInfoFor(
  rt: Runtime<any>,
  principal: McpPrincipal,
): AuthInfo {
  return {
    token: "",
    clientId: principal.clientId,
    scopes: principal.scopes,
    // Goes into scope challenges, so clients find the authorization server again for step-up.
    resourceMetadataUrl: rt.urls.protectedResourceMetadata,
    extra: { principal },
  };
}

export function createMcpEndpoint<User>(
  rt: Runtime<User>,
  confirmations: Confirmations,
) {
  const builtins: AnyMcpTool<User>[] = [];
  if (rt.config.whoami ?? true) builtins.push(whoamiTool(rt));
  const tools = [...builtins, ...rt.tools.values()];
  const limit = rt.config.rateLimit;
  // One request can carry a batch of tool calls, so they're limited on their own too.
  const toolCallLimiter = limit === false ? null : createRateLimiter(limit);
  const log =
    rt.config.log ??
    ((entry: McpLogEntry) => console.log(JSON.stringify({ mcpTool: entry })));

  function buildServer(principal: McpPrincipal): McpServer {
    const server = new McpServer(
      {
        name: rt.config.name,
        title: rt.config.title,
        version: rt.config.version ?? "1.0.0",
      },
      {
        instructions: rt.config.instructions,
        requestState: { verify: confirmations.verifierFor(principal) },
        // Answering input_required for 2025-era clients needs a session, and this
        // server has none. Those clients never get input_required (they get the link).
        inputRequired: { legacyShim: false },
      },
    );

    for (const tool of tools) {
      const behavior = tool.insufficientScope ?? rt.insufficientScope;
      const allowed = hasScope(rt, principal, tool.scope);
      // Hidden tools aren't registered, so calling one fails like an unknown tool.
      if (!allowed && behavior === "hide") continue;

      const destructive = isDestructive(tool);
      const outputSchema: z.ZodType | undefined = destructive
        ? destructiveOutput(tool.output)
        : tool.output;
      server.registerTool(
        tool.name,
        {
          title: tool.title,
          description: destructive
            ? tool.description + DESTRUCTIVE_DESCRIPTION_SUFFIX
            : tool.description,
          inputSchema: tool.input,
          outputSchema,
          annotations: {
            title: tool.title,
            readOnlyHint: tool.readOnly ?? false,
            destructiveHint: destructive || (tool.destructiveHint ?? false),
            idempotentHint: tool.idempotent ?? false,
            openWorldHint: tool.openWorld ?? false,
          },
          // Missing scope: the endpoint answers 403 insufficient_scope instead of
          // running the tool, and the client asks the user to allow more (step-up).
          scopeChallenge: () =>
            tool.scope && !hasScope(rt, principal, tool.scope)
              ? {
                  scopes: stepUpScopes(rt, principal, tool.scope),
                  // RFC 6750's error-description grammar has no double quotes or backslashes.
                  errorDescription: `${tool.name} needs the ${tool.scope} permission`,
                }
              : undefined,
        },
        async (
          args: Record<string, unknown>,
          ctx: ServerContext,
        ): Promise<CallToolResult | InputRequiredResult> => {
          const retryAfter = await toolCallLimiter?.hit(principal.connectionId);
          if (retryAfter)
            return toolErrorResult({
              code: "rate_limited",
              message: "Too many tool calls.",
              nextStep: `Wait ${retryAfter} seconds, then call it again.`,
            });
          const started = Date.now();
          let outcome: McpLogEntry["outcome"] = "error";
          try {
            if (destructive && principal.requireConfirmation) {
              const result =
                (await confirmations.resume(tool, principal, ctx)) ??
                (await confirmations.request(tool, args, principal, ctx));
              if (isInputRequiredResult(result)) {
                outcome = "confirmation_required";
                return result;
              }
              if ("error" in result) return toolErrorResult(result.error);
              outcome =
                result.status === "confirmation_required"
                  ? "confirmation_required"
                  : "ok";
              return success(result, outputSchema);
            }
            const result = await runTool(rt, tool, args, principal);
            outcome = "ok";
            return success(
              destructive
                ? ({
                    status: "completed",
                    result,
                  } satisfies ConfirmationEnvelope)
                : result,
              outputSchema,
            );
          } catch (e) {
            return toolErrorResult(toToolError(e));
          } finally {
            log({
              tool: tool.name,
              userId: principal.userId,
              connectionId: principal.connectionId,
              durationMs: Date.now() - started,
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
    if (!principal)
      throw new Error(
        "MCP requests must be authenticated before they reach the handler.",
      );
    return buildServer(principal);
  });
}
