import { createWaspMcp, defineMcpToolFor } from '@wasp/lib-mcp/node'
import type { AuthUser } from 'wasp/auth'
import { makeAuthUserIfPossible } from 'wasp/auth/user'
import { config, env, prisma } from 'wasp/server'
import { getAuthUserData } from 'wasp/server/auth/session'
import { createMcpStore } from './store.js'
import { getTasks as _waspMcpOperation_getTasks } from "wasp/server/operations"
import { getTasksInput as _waspMcpInput_getTasks } from "../../../../../src/tasks/schemas"
import { tasksOut as _waspMcpOutput_getTasks } from "../../../../../src/tasks/schemas"
import { getTaskStats as _waspMcpOperation_getTaskStats } from "wasp/server/operations"
import { getTasksInput as _waspMcpInput_getTaskStats } from "../../../../../src/tasks/schemas"
import { deleteTask as _waspMcpOperation_deleteTask } from "wasp/server/operations"
import { deleteTaskInput as _waspMcpInput_deleteTask } from "../../../../../src/tasks/schemas"
import { describeDeleteTask as _waspMcpDescribe_deleteTask } from "../../../../../src/tasks/describe"
import { createTask as _waspMcpOperation_createTask } from "wasp/server/operations"
import { createTaskInput as _waspMcpInput_createTask } from "../../../../../src/tasks/schemas"
import { taskOut as _waspMcpOutput_createTask } from "../../../../../src/tasks/schemas"

const defineTool = defineMcpToolFor<AuthUser>()

const mcpScopes = {
  "tasks:read": {
    label: "View your tasks",
  },
  "tasks:write": {
    label: "Add and change your tasks",
    description: "Including marking them done.",
    implies: ["tasks:read"],
  },
}

const tools = [
  defineTool({
    name: "list_tasks",
    title: "List tasks",
    scope: "tasks:read",
    description: "Lists the user's tasks, newest first. Pass `done` to filter by status.",
    input: _waspMcpInput_getTasks,
    output: _waspMcpOutput_getTasks,
    readOnly: true,
    idempotent: false,
    openWorld: false,
    destructive: false,
    // Call the operation through an arrow because `wasp/server/operations` and this module can import each other.
    operation: (args, context) => _waspMcpOperation_getTasks(args, context),
  }),
  defineTool({
    name: "get_task_stats",
    description: "Counts the user's open and done tasks.",
    input: _waspMcpInput_getTaskStats,
    readOnly: true,
    idempotent: true,
    openWorld: false,
    destructive: false,
    // Call the operation through an arrow because `wasp/server/operations` and this module can import each other.
    operation: (args, context) => _waspMcpOperation_getTaskStats(args, context),
  }),
  defineTool({
    name: "delete_task",
    scope: "tasks:write",
    description: "Deletes one of the user's tasks for good.",
    input: _waspMcpInput_deleteTask,
    readOnly: false,
    idempotent: false,
    openWorld: false,
    destructive: {
      describe: (args, context) => _waspMcpDescribe_deleteTask(args, context),
    },
    // Call the operation through an arrow because `wasp/server/operations` and this module can import each other.
    operation: (args, context) => _waspMcpOperation_deleteTask(args, context),
  }),
  defineTool({
    name: "create_task",
    scope: "tasks:write",
    description: "Adds a task to the user's list and returns it.",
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
  name: "waspApp",
  title: "wasp-app",
  instructions: "Tasks keeps the user's to-do list. Start with list_tasks; use create_task to add one.",
  scopes: mcpScopes,
  initialScopes: ["tasks:read"],
  whoamiTool: true,
  tools,
  urls: {
    serverUrl: config.serverUrl,
    frontendUrl: config.frontendUrl,
    consentPath: "/connect",
    confirmPath: (actionId) =>
      "/confirm" + '?action=' + encodeURIComponent(actionId),
  },
  store: createMcpStore(),
  rateLimit: {"maxRequests":50},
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
