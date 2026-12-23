import type { JsonValue, PendingActionOutcome } from "../../pendingActions";
import { createPrincipalFromConnection } from "../authenticate";
import type { AnyMcpTool, McpDescribeResult, McpPrincipal } from "../config";
import { normalizeToolError } from "../errors";
import type { McpRuntime } from "../runtime";
import type { PendingActionRecord } from "../store";
import {
  createOperationContext,
  hasScope,
  runTool,
  serializeToolOutput,
} from "../tools";

export async function describeAction<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  args: unknown,
  principal: McpPrincipal,
): Promise<McpDescribeResult> {
  const customDescribe =
    typeof tool.destructive === "object"
      ? tool.destructive.describe
      : undefined;
  if (customDescribe) {
    return customDescribe(
      args as never,
      await createOperationContext(runtime, principal),
    );
  }
  return {
    title: tool.title ?? tool.name,
    details: JSON.stringify(args),
  };
}

export async function executeApprovedAction<User>(
  runtime: McpRuntime<User>,
  action: PendingActionRecord,
): Promise<PendingActionOutcome> {
  const tool = runtime.tools.get(action.toolName);
  if (!tool) {
    return {
      ok: false,
      error: {
        code: "not_found",
        message: `The tool ${action.toolName} no longer exists.`,
      },
    };
  }

  const connection = await runtime.connections.getConnection(
    action.connectionId,
  );
  if (!connection || connection.revokedAt) {
    return {
      ok: false,
      error: {
        code: "unauthorized",
        message: "The connection that asked for this was revoked.",
      },
    };
  }

  const principal = createPrincipalFromConnection(connection);
  if (!hasScope(runtime, principal, tool.scope)) {
    return {
      ok: false,
      error: {
        code: "forbidden",
        message: `The connection no longer has the "${tool.scope}" permission.`,
      },
    };
  }

  try {
    // Args were already validated and transformed by the MCP SDK when originally called.
    const result = await runTool(
      runtime,
      tool,
      action.args as Record<string, unknown>,
      principal,
    );
    return serializeStorableOutcome(result, tool.output);
  } catch (e) {
    return { ok: false, error: normalizeToolError(e) };
  }
}

function serializeStorableOutcome(
  result: unknown,
  outputSchema: AnyMcpTool["output"],
): PendingActionOutcome {
  try {
    return {
      ok: true,
      result: serializeToolOutput(result, outputSchema) as JsonValue,
    };
  } catch (e) {
    console.error("[wasp:mcp]", e);
    return {
      ok: false,
      error: {
        code: "internal",
        message: "It ran, but its result couldn't be saved.",
      },
    };
  }
}
