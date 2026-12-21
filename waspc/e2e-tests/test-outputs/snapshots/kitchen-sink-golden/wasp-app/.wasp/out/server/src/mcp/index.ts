import { createWaspMcp, defineMcpToolFor } from '@wasp/lib-mcp/node'
import type { AuthUser } from 'wasp/auth'
import { makeAuthUserIfPossible } from 'wasp/auth/user'
import { config, env, prisma } from 'wasp/server'
import { getAuthUserData } from 'wasp/server/auth/session'
import { createMcpStore } from './store.js'
import { getTasks as _waspMcpOperation_getTasks } from "wasp/server/operations"
import { GetTasksInput as _waspMcpInput_getTasks } from "../../../../../src/features/mcp/schemas"
import { createTask as _waspMcpOperation_createTask } from "wasp/server/operations"
import { CreateTaskInput as _waspMcpInput_createTask } from "../../../../../src/features/mcp/schemas"
import { CreateTaskOutput as _waspMcpOutput_createTask } from "../../../../../src/features/mcp/schemas"

const defineTool = defineMcpToolFor<AuthUser>()

const mcpScopes = {
}

const tools = [
  defineTool({
    name: "get_tasks",
    description: "Lists the user's tasks, oldest first.",
    input: _waspMcpInput_getTasks,
    readOnly: true,
    idempotent: false,
    openWorld: false,
    destructive: false,
    // Call the operation through an arrow because `wasp/server/operations` and this module can import each other.
    operation: (args, context) => _waspMcpOperation_getTasks(args, context),
  }),
  defineTool({
    name: "create_task",
    description: "Creates a task with the given description.",
    input: _waspMcpInput_createTask,
    output: _waspMcpOutput_createTask,
    readOnly: false,
    idempotent: false,
    openWorld: false,
    destructive: false,
    // Call the operation through an arrow because `wasp/server/operations` and this module can import each other.
    operation: (args, context) => _waspMcpOperation_createTask(args, context),
  }),
]

export const mcp = createWaspMcp<AuthUser>({
  name: "KitchenSink",
  title: "Wasp Kitchen Sink",
  instructions: "Kitchen Sink keeps tasks. Use get_tasks first.",
  scopes: mcpScopes,
  whoamiTool: true,
  tools,
  urls: {
    serverUrl: config.serverUrl,
    frontendUrl: config.frontendUrl,
    consentPath: "/oauth/authorize",
  },
  store: createMcpStore(),
  getUser: getUserByAuthId,
  describeUser,
  secret: env.MCP_SECRET,
  allowLoopbackClients: config.isDevelopment,
})

async function getUserByAuthId(authId: string): Promise<AuthUser | null> {
  const authRecord = await prisma.auth.findUnique({
    where: { id: authId },
    select: { userId: true },
  })
  if (!authRecord || authRecord.userId === null) {
    return null
  }
  try {
    return makeAuthUserIfPossible(await getAuthUserData(authRecord.userId))
  } catch {
    return null
  }
}

function describeUser(user: AuthUser): Record<string, unknown> {
  // JSON cannot serialize a BigInt user id.
  const id = typeof user.id === 'bigint' ? String(user.id) : user.id
  return { id }
}
