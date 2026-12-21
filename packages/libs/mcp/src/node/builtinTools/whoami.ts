import { z } from "zod";
import type { AnyMcpTool } from "../config";
import type { McpRuntime } from "../runtime";

export function createWhoamiTool<User>(
  runtime: McpRuntime<User>,
): AnyMcpTool<User> {
  const describeUser = runtime.config.describeUser;

  return {
    name: "whoami",
    title: "Who am I",
    description: `Returns the ${runtime.appLabel} account this connection acts for. Call it first if you're unsure who you're acting as.`,
    input: z.object({}),
    output: z.object({
      user: z.record(z.string(), z.unknown()),
      client: z.object({ id: z.string(), name: z.string() }),
    }),
    readOnly: true,
    idempotent: true,
    operation: async (_args, { user, mcp }) => ({
      user: describeUser ? describeUser(user) : { id: readUserId(user) },
      client: { id: mcp.connection.clientId, name: mcp.connection.clientName },
    }),
  };
}

function readUserId(user: unknown): unknown {
  if (typeof user === "object" && user !== null && "id" in user) {
    return user.id;
  }
  return null;
}
