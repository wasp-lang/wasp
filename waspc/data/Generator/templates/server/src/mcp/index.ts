{{={= =}=}}
import { createWaspMcp, defineMcpToolFor } from '@wasp/lib-mcp/node'
import type { AuthUser } from 'wasp/auth'
import { makeAuthUserIfPossible } from 'wasp/auth/user'
import { config, env, prisma } from 'wasp/server'
import { getAuthUserData } from 'wasp/server/auth/session'
import { createMcpStore } from './store.js'
{=# tools =}
{=& operation.importStatement =}
{=& input.importStatement =}
{=# output.isDefined =}
{=& output.importStatement =}
{=/ output.isDefined =}
{=# describe.isDefined =}
{=& describe.importStatement =}
{=/ describe.isDefined =}
{=/ tools =}

const defineTool = defineMcpToolFor<AuthUser>()

const mcpScopes = {
  {=# scopes =}
  {=& name =}: {
    label: {=& label =},
    {=# description =}
    description: {=& description =},
    {=/ description =}
    {=# impliesJson =}
    implies: {=& impliesJson =},
    {=/ impliesJson =}
  },
  {=/ scopes =}
}

const tools = [
  {=# tools =}
  defineTool({
    name: {=& name =},
    {=# title =}
    title: {=& title =},
    {=/ title =}
    {=# scope =}
    scope: {=& scope =},
    {=/ scope =}
    {=# insufficientScopeJson =}
    insufficientScope: {=& insufficientScopeJson =},
    {=/ insufficientScopeJson =}
    description: {=& description =},
    input: {= input.importIdentifier =},
    {=# output.isDefined =}
    output: {= output.importIdentifier =},
    {=/ output.isDefined =}
    readOnly: {=# readOnly =}true{=/ readOnly =}{=^ readOnly =}false{=/ readOnly =},
    idempotent: {=# idempotent =}true{=/ idempotent =}{=^ idempotent =}false{=/ idempotent =},
    openWorld: {=# openWorld =}true{=/ openWorld =}{=^ openWorld =}false{=/ openWorld =},
    {=# describe.isDefined =}
    destructive: {
      describe: (args, context) => {= describe.importIdentifier =}(args, context),
    },
    {=/ describe.isDefined =}
    {=^ describe.isDefined =}
    destructive: {=# destructive =}true{=/ destructive =}{=^ destructive =}false{=/ destructive =},
    {=/ describe.isDefined =}
    // Call the operation through an arrow because `wasp/server/operations` and this module can import each other.
    operation: (args, context) => {= operation.importIdentifier =}(args, context),
  }),
  {=/ tools =}
]

export const mcp = createWaspMcp<AuthUser>({
  name: {=& appName =},
  title: {=& appTitle =},
  instructions: {=& instructions =},
  scopes: mcpScopes,
  {=# initialScopesJson =}
  initialScopes: {=& initialScopesJson =},
  {=/ initialScopesJson =}
  {=# insufficientScopeJson =}
  insufficientScope: {=& insufficientScopeJson =},
  {=/ insufficientScopeJson =}
  whoamiTool: {=# whoamiTool =}true{=/ whoamiTool =}{=^ whoamiTool =}false{=/ whoamiTool =},
  tools,
  urls: {
    serverUrl: config.serverUrl,
    frontendUrl: config.frontendUrl,
    consentPath: {=& consentPath =},
    {=# confirmPath =}
    confirmPath: (actionId) =>
      {=& confirmPath =} + '?action=' + encodeURIComponent(actionId),
    {=/ confirmPath =}
  },
  store: createMcpStore(),
  {=# rateLimitJson =}
  rateLimit: {=& rateLimitJson =},
  {=/ rateLimitJson =}
  getUser: getUserByAuthId,
  describeUser,
  secret: env.{= mcpSecretEnvVarName =},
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
