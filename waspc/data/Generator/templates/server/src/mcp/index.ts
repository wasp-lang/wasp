{{={= =}=}}
import { createWaspMcp, defineMcpToolFor } from '@wasp/lib-mcp/node'
import type { AuthUser } from 'wasp/auth'
import { makeAuthUserIfPossible } from 'wasp/auth/user'
import { config, env, prisma } from 'wasp/server'
import { getAuthUserData } from 'wasp/server/auth/session'
import {
  {=# tools =}
  {= operationName =} as {= operationAlias =},
  {=/ tools =}
} from 'wasp/server/operations'
import { createMcpStore } from './store.js'
{=# tools =}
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
  {=& nameLiteral =}: {
    label: {=& labelLiteral =},
    {=# descriptionLiteral =}
    description: {=& descriptionLiteral =},
    {=/ descriptionLiteral =}
    {=# impliesJson =}
    implies: {=& impliesJson =},
    {=/ impliesJson =}
  },
  {=/ scopes =}
}

// Tools call their operation through an arrow instead of a direct reference,
// because `wasp/server/operations` and this module can import each other.
const tools = [
  {=# tools =}
  defineTool({
    name: {=& nameLiteral =},
    {=# titleLiteral =}
    title: {=& titleLiteral =},
    {=/ titleLiteral =}
    {=# scopeLiteral =}
    scope: {=& scopeLiteral =},
    {=/ scopeLiteral =}
    {=# insufficientScopeJson =}
    insufficientScope: {=& insufficientScopeJson =},
    {=/ insufficientScopeJson =}
    description: {=& descriptionLiteral =},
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
    operation: (args, context) => {= operationAlias =}(args, context),
  }),
  {=/ tools =}
]

export const mcp = createWaspMcp<AuthUser>({
  name: {=& appNameLiteral =},
  title: {=& appTitleLiteral =},
  instructions: {=& instructionsLiteral =},
  scopes: mcpScopes,
  {=# initialScopesJson =}
  initialScopes: {=& initialScopesJson =},
  {=/ initialScopesJson =}
  {=# insufficientScopeJson =}
  insufficientScope: {=& insufficientScopeJson =},
  {=/ insufficientScopeJson =}
  enableWhoamiTool: {=# enableWhoamiTool =}true{=/ enableWhoamiTool =}{=^ enableWhoamiTool =}false{=/ enableWhoamiTool =},
  tools,
  urls: {
    serverUrl: config.serverUrl,
    frontendUrl: config.frontendUrl,
    consentPath: {=& consentPathLiteral =},
    {=# confirmPathLiteral =}
    confirmPath: (actionId) =>
      {=& confirmPathLiteral =} + '?action=' + encodeURIComponent(actionId),
    {=/ confirmPathLiteral =}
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
