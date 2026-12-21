import { HttpError } from "@wasp/lib-sdk-core";
import type { AnyMcpTool, McpOperationContext, McpPrincipal } from "./config";
import type { McpRuntime } from "./runtime";

export async function runTool<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  args: Record<string, unknown>,
  principal: McpPrincipal,
): Promise<unknown> {
  const context = await createOperationContext(runtime, principal);
  return tool.operation(args as never, context);
}

async function createOperationContext<User>(
  runtime: McpRuntime<User>,
  principal: McpPrincipal,
): Promise<McpOperationContext<User>> {
  const user = await runtime.config.getUser(principal.userId);
  if (user === null) {
    throw new HttpError(401, "The connected user no longer exists.");
  }
  return {
    user,
    mcp: {
      connection: {
        id: principal.connectionId,
        clientId: principal.clientId,
        clientName: principal.clientName,
      },
    },
  };
}
