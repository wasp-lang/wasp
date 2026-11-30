// The MCP endpoint. Stateless: a fresh server is built for each request's
// principal, so any instance can answer any request, including a 2026-07-28
// retry. One handler serves both protocol eras.
import {
  createMcpHandler,
  McpServer,
  type AuthInfo,
  type CallToolResult,
} from "@modelcontextprotocol/server";
import type { AnyMcpTool, McpLogEntry, McpPrincipal } from "./config";
import { toolErrorResult, toToolError } from "./errors";
import type { Runtime } from "./runtime";
import { runTool, whoamiTool } from "./tools";

const isPlainObject = (value: unknown): value is Record<string, unknown> =>
  typeof value === "object" && value !== null && !Array.isArray(value);

/**
 * A tool's result as MCP content. A tool with an output schema must return
 * structured content, even an array or nothing (the SDK adapts non-objects
 * for older clients). An operation that returns nothing gives `null`.
 */
function success(result: unknown, hasOutputSchema: boolean): CallToolResult {
  const value = result ?? null;
  return {
    ...((hasOutputSchema || isPlainObject(value)) && {
      structuredContent: value as CallToolResult["structuredContent"],
    }),
    content: [{ type: "text", text: JSON.stringify(value) }],
  };
}

export function authInfoFor(principal: McpPrincipal): AuthInfo {
  return {
    token: "",
    clientId: principal.clientId,
    scopes: [],
    extra: { principal },
  };
}

export function createMcpEndpoint<User>(rt: Runtime<User>) {
  const builtins: AnyMcpTool<User>[] = [];
  if (rt.config.whoami ?? true) builtins.push(whoamiTool(rt));
  const tools = [...builtins, ...rt.tools.values()];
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
      },
    );

    for (const tool of tools) {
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
        },
        async (args: Record<string, unknown>): Promise<CallToolResult> => {
          const started = Date.now();
          let outcome: McpLogEntry["outcome"] = "error";
          try {
            const result = await runTool(rt, tool, args, principal);
            outcome = "ok";
            return success(result, tool.output !== undefined);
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
