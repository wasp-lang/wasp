// The app's MCP server, from `app.mcp` and the operations with `expose.mcp`.
import {
  createPrismaStore,
  createWaspMcp,
  defineMcpToolFor,
  type McpOperationContext,
} from '@wasp/lib-mcp/node'
import type { AuthUser } from 'wasp/auth'
import { makeAuthUserIfPossible } from 'wasp/auth/user'
import { config, env, prisma } from 'wasp/server'
import { getAuthUserData } from 'wasp/server/auth/session'
import { describeUser } from 'wasp/server/mcp'
import {
  getTasks as _waspMcpOperation_getTasks,
  createTask as _waspMcpOperation_createTask,
} from 'wasp/server/operations'
import { GetTasksInput as _waspMcpInput_getTasks } from "../../../../../src/features/mcp/schemas"
import { CreateTaskInput as _waspMcpInput_createTask } from "../../../../../src/features/mcp/schemas"

const defineTool = defineMcpToolFor<AuthUser>()

/** The scopes users can grant a client (`app.mcp.scopes`), in declaration order. */
const mcpScopes = {}

// An operation as a tool calls it. In the server build, `wasp/server/operations`
// only knows operations as `Payload` in and out (their own types come from the
// user's code), so the tool's schemas can't be checked against them here. The
// schemas move onto the operations in v1 (D4), which brings that check.
type ToolOperation = (
  args: unknown,
  context: McpOperationContext<AuthUser>,
) => Promise<any>

// Tools call their operation through an arrow instead of a direct reference,
// because `wasp/server/operations` and this module can import each other.
const tools = [
  defineTool({
    name: "get_tasks",
    description: "Lists the user's tasks, oldest first.",
    input: _waspMcpInput_getTasks,
    readOnly: true,
    idempotent: false,
    openWorld: false,
    // Destructive tools wait for the user's approval on the confirm page.
    destructive: false,
    operation: (args, context) =>
      (_waspMcpOperation_getTasks as unknown as ToolOperation)(args, context),
  }),
  defineTool({
    name: "create_task",
    description: "Creates a task with the given description.",
    input: _waspMcpInput_createTask,
    readOnly: false,
    idempotent: false,
    openWorld: false,
    // Destructive tools wait for the user's approval on the confirm page.
    destructive: false,
    operation: (args, context) =>
      (_waspMcpOperation_createTask as unknown as ToolOperation)(args, context),
  }),
]

export const mcp = createWaspMcp<AuthUser>({
  name: "KitchenSink",
  title: "Wasp Kitchen Sink",
  instructions: "Kitchen Sink keeps tasks. Use get_tasks first.",
  scopes: mcpScopes,
  whoami: true,
  tools,
  urls: {
    serverUrl: config.serverUrl,
    frontendUrl: config.frontendUrl,
    consentPath: "/oauth/authorize",
  },
  // The McpConnection, McpPendingAction and McpRateLimit models Wasp adds
  // to the Prisma schema. Rate-limit counts are shared across server instances.
  store: createPrismaStore(prisma, {
    userIdToDb: (userId) => Number(userId),
  }),
  getUser: async (userId) =>
    makeAuthUserIfPossible(await getAuthUserData(Number(userId))),
  describeUser,
  secret: env.MCP_SECRET,
  allowLoopbackClients: config.isDevelopment,
})
