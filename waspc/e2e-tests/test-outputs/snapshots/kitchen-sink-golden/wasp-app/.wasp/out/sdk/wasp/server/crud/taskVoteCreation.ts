import type {
  AuthenticatedActionDefinition,
  AuthenticatedQueryDefinition,
  _TaskVote,
} from "../_types";
import type { Prisma } from "@prisma/client";
import type { Payload, SuperJSONObject } from "../../core/serialization/index.js";
import type {
  TaskVote,
} from "../../entities/index.js";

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
 *
 * The types with the `Resolved` suffix are the types that are used internally by the Wasp client
 * to implement full-stack type safety.
 */


type CreateInput = SuperJSONObject & Pick<
  Prisma.TaskVoteUncheckedCreateInput,
  Prisma.TaskVoteScalarFieldEnum
>
type CreateOutput = _WaspEntity
export type CreateActionResolved = taskVoteCreation.CreateAction<CreateInput, CreateOutput>


