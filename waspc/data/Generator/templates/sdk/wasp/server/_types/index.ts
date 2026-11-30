{{={= =}=}}
import type { Expand } from '@wasp/lib-sdk-core'
import type { Request, Response } from 'express'
import type {
  ParamsDictionary as ExpressParams,
  Query as ExpressQuery,
} from 'express-serve-static-core'
import { prisma } from '../index.js'
{=# isAuthEnabled =}
import type { AuthUser } from '../../auth/user.js'
{=/ isAuthEnabled =}
import type { _Entity } from './taggedEntities'
import type { Payload } from '../../core/serialization/index.js'

export * from "./taggedEntities"
export * from "../../core/serialization/index.js"

export type UnauthenticatedQueryDefinition<
  Entities extends _Entity[],
  Input extends Payload,
  Output extends Payload
> = UnauthenticatedOperationDefinition<Entities, Input, Output>

export type UnauthenticatedActionDefinition<
  Entities extends _Entity[],
  Input extends Payload,
  Output extends Payload
> = UnauthenticatedOperationDefinition<Entities, Input, Output>

{=# isAuthEnabled =}
export type AuthenticatedQueryDefinition<
  Entities extends _Entity[],
  Input extends Payload,
  Output extends Payload
> = AuthenticatedOperationDefinition<Entities, Input, Output>

export type AuthenticatedActionDefinition<
  Entities extends _Entity[],
  Input extends Payload,
  Output extends Payload
> = AuthenticatedOperationDefinition<Entities, Input, Output>

export type AuthenticatedOperationDefinition<
  Entities extends _Entity[],
  Input extends Payload,
  Output extends Payload
> = (
  args: Input,
  context: ContextWithUser<Entities>
) => Output | Promise<Output>

export type AuthenticatedApi<
  Entities extends _Entity[],
  Params extends ExpressParams,
  ResBody,
  ReqBody,
  ReqQuery extends ExpressQuery,
  Locals extends Record<string, any>
> = (
  req: Request<Params, ResBody, ReqBody, ReqQuery, Locals>,
  res: Response<ResBody, Locals>,
  context: ContextWithUser<Entities>,
) => void

{=/ isAuthEnabled =}
export type UnauthenticatedOperationDefinition<
  Entities extends _Entity[],
  Input extends Payload,
  Output extends Payload
> = (args: Input, context: Context<Entities>) => Output | Promise<Output>

export type Api<
  Entities extends _Entity[],
  Params extends ExpressParams,
  ResBody,
  ReqBody,
  ReqQuery extends ExpressQuery,
  Locals extends Record<string, any>
> = (
  req: Request<Params, ResBody, ReqBody, ReqQuery, Locals>,
  res: Response<ResBody, Locals>,
  context: Context<Entities>,
) => void

export type EntityMap<Entities extends _Entity[]> = {
  [EntityName in Entities[number]["_entityName"]]: PrismaDelegate[EntityName]
}

export type PrismaDelegate = {
  {=# entities =}
  "{= name =}": typeof prisma.{= prismaIdentifier =},
  {=/ entities =}
}

type Context<Entities extends _Entity[]> = Expand<{
  entities: Expand<EntityMap<Entities>>
  /**
   * Aborts when the client disconnects before the response has been fully
   * sent (e.g., the request timed out, was cancelled, or the tab was closed).
   *
   * Cancellation is cooperative: Wasp doesn't stop your code. Pass the signal
   * to `fetch` and other APIs that accept an `AbortSignal`, or check
   * `signal.aborted` to stop early. If your code then throws the signal's
   * abort error, Wasp doesn't report it as an unexpected error.
   *
   * When an operation is called from server code through
   * `wasp/server/operations`, it gets the `signal` passed in the context it
   * was called with (e.g., `{ user: context.user, signal: context.signal }`
   * from another handler), or a signal that never aborts if none was passed.
   */
  signal: AbortSignal
}>

{=# isAuthEnabled =}
type ContextWithUser<Entities extends _Entity[]> = Expand<
  Context<Entities> & { user?: AuthUser }
>
{=/ isAuthEnabled =}
