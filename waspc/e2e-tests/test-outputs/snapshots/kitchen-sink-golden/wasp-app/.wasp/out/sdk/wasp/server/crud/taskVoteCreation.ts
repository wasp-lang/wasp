import type {
  AuthenticatedActionDefinition,
  AuthenticatedQueryDefinition,
  _TaskVote,
} from "../_types";
import type { Prisma } from "@prisma/client";
import type { Payload, SuperJSONObject } from "../../core/serialization/index";
import type {
  TaskVote,
} from "wasp/entities";
import type { FromRegisterPath } from '../../types/register'

type _WaspEntityTagged = _TaskVote
type _WaspEntity = TaskVote

/**
 * PUBLIC API
 */
export declare namespace taskVoteCreation {

  export type CreateAction<Input extends Payload = never, Output extends Payload = Payload> = AuthenticatedActionDefinition<[_WaspEntityTagged], Input, Output>
}

/**
 * PRIVATE API
 */

type CreateInput = SuperJSONObject & Pick<
  Prisma.TaskVoteUncheckedCreateInput,
  Prisma.TaskVoteScalarFieldEnum
>
type CreateOutput = _WaspEntity
export type RegisteredCreateAction = FromRegisterPath<['crudOverrides', 'taskVoteCreation', 'Create'], taskVoteCreation.CreateAction<CreateInput, CreateOutput>>
