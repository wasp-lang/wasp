import { HttpError, type NonEmptyArray } from "@wasp/lib-sdk-core";
import { expandScopes } from "../scopes";
import type { AnyMcpTool, McpOperationContext, McpPrincipal } from "./config";
import type { McpRuntime, McpRuntimeBase } from "./runtime";

export async function runTool<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  args: Record<string, unknown>,
  principal: McpPrincipal,
): Promise<unknown> {
  const context = await createOperationContext(runtime, principal);
  return tool.operation(args as never, context);
}

export function hasScope(
  runtime: McpRuntimeBase,
  principal: McpPrincipal,
  scope: string | undefined,
): boolean {
  if (!scope) {
    return true;
  }
  return expandScopes(runtime.scopes, principal.scopes).includes(scope);
}

export function getStepUpScopes(
  runtime: McpRuntimeBase,
  principal: McpPrincipal,
  requiredScope: string,
): NonEmptyArray<string> {
  return expandScopes(runtime.scopes, [
    ...principal.scopes,
    requiredScope,
  ]) as NonEmptyArray<string>;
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
      scopes: expandScopes(runtime.scopes, principal.scopes),
      connection: {
        id: principal.connectionId,
        clientId: principal.clientId,
        clientName: principal.clientName,
      },
    },
  };
}
