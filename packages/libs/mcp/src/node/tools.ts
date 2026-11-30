// Running tools, plus the built-in whoami tool.
import { z } from "zod";
import { expandScopes } from "../scopes";
import type { AnyMcpTool, McpOperationContext, McpPrincipal } from "./config";
import type { Runtime } from "./runtime";

const WHOAMI_TOOL_NAME = "whoami";

/** The context a tool's operation gets: the connection's user, and `mcp` describing the connection. */
export async function operationContext<User>(
  rt: Runtime<User>,
  principal: McpPrincipal,
): Promise<McpOperationContext<User>> {
  return {
    user: await rt.config.getUser(principal.userId),
    mcp: {
      scopes: expandScopes(rt.scopes, principal.scopes),
      connection: {
        id: principal.connectionId,
        clientId: principal.clientId,
        clientName: principal.clientName,
      },
    },
  };
}

/**
 * Validates the args and calls the tool's operation. This check stands in for
 * the one the SDK wrapper will do (D21). The result isn't parsed: Wasp never
 * validates output (D22).
 */
export async function runTool<User>(
  rt: Runtime<User>,
  tool: AnyMcpTool<User>,
  rawArgs: unknown,
  principal: McpPrincipal,
): Promise<unknown> {
  const args = tool.input.parse(rawArgs ?? {});
  return tool.operation(args, await operationContext(rt, principal));
}

export const hasScope = (
  rt: Runtime<any>,
  principal: McpPrincipal,
  scope: string | undefined,
): boolean =>
  !scope || expandScopes(rt.scopes, principal.scopes).includes(scope);

/** The scopes to ask for in a step-up: what's granted plus what's missing, so re-consent keeps the other tools. */
export function stepUpScopes(
  rt: Runtime<any>,
  principal: McpPrincipal,
  scope: string,
): [string, ...string[]] {
  const scopes = expandScopes(rt.scopes, [...principal.scopes, scope]);
  return scopes as [string, ...string[]];
}

export function whoamiTool<User>(rt: Runtime<User>): AnyMcpTool<User> {
  const describeUser = rt.config.describeUser;
  return {
    name: WHOAMI_TOOL_NAME,
    title: "Who am I",
    description: `Returns the ${rt.config.title ?? rt.config.name} account this connection acts for, and the permissions (scopes) it was granted. Call it first if you're unsure what you can do.`,
    input: z.object({}),
    output: z.object({
      user: z.record(z.string(), z.unknown()),
      scopes: z.array(z.string()),
      client: z.object({ id: z.string(), name: z.string() }),
    }),
    readOnly: true,
    idempotent: true,
    operation: async (_args, { user, mcp }) => ({
      user: describeUser
        ? describeUser(user)
        : { id: (user as { id?: unknown } | null)?.id ?? null },
      scopes: mcp.scopes,
      client: { id: mcp.connection.clientId, name: mcp.connection.clientName },
    }),
  };
}
