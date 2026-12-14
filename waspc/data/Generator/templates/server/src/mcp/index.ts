{{={= =}=}}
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
  {=# tools =}
  {= operationName =} as {= operationAlias =},
  {=/ tools =}
} from 'wasp/server/operations'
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

/** The scopes users can grant a client (`app.mcp.scopes`), in declaration order. */
const mcpScopes = {=& scopesLiteral =}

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
    readOnly: {= readOnly =},
    idempotent: {= idempotent =},
    openWorld: {= openWorld =},
    // Destructive tools wait for the user's approval on the confirm page.
    {=# describe.isDefined =}
    destructive: {
      // Writes what the confirm page shows.
      describe: (args, context) =>
        {= describe.importIdentifier =}(args, context),
    },
    {=/ describe.isDefined =}
    {=^ describe.isDefined =}
    destructive: {= destructive =},
    {=/ describe.isDefined =}
    operation: (args, context) =>
      ({= operationAlias =} as unknown as ToolOperation)(args, context),
  }),
  {=/ tools =}
]

export const mcp = createWaspMcp<AuthUser>({
  name: {=& appNameLiteral =},
  title: {=& appTitleLiteral =},
  instructions: {=& instructionsLiteral =},
  scopes: mcpScopes,
  {=# initialScopesLiteral =}
  // What clients ask for when they first connect.
  initialScopes: {=& initialScopesLiteral =},
  {=/ initialScopesLiteral =}
  {=# insufficientScopeJson =}
  // 'stepUp' (the default): tools whose scope wasn't granted are listed, and
  // calling one asks the user to allow it. 'hide': they aren't listed.
  insufficientScope: {=& insufficientScopeJson =},
  {=/ insufficientScopeJson =}
  whoami: {= whoami =},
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
  // The McpConnection, McpPendingAction and McpRateLimit models Wasp adds
  // to the Prisma schema. Rate-limit counts are shared across server instances.
  store: createPrismaStore(prisma, {
    userIdToDb: (userId) => {=& userIdFromString =},
  }),
  {=# rateLimitJson =}
  rateLimit: {=& rateLimitJson =},
  {=/ rateLimitJson =}
  getUser: async (userId) =>
    makeAuthUserIfPossible(await getAuthUserData({=& userIdFromString =})),
  describeUser,
  secret: env.{= mcpSecretEnvVarName =},
  allowLoopbackClients: config.isDevelopment,
})
