import { createAction } from "../operations/actions/core";
import { createQuery } from "../operations/queries/core";
import { makeUseActionFor, makeUseQueryFor, type ActionFor, type QueryFor, type UseActionFor, type UseQueryFor } from "@wasp.sh/lib-sdk-core/browser";
import type {
  RegisteredCreateAction,
} from "../../server/crud/taskVoteCreation";

// PUBLIC API
export const taskVoteCreation: TaskVoteCrud = createCrud();

// PUBLIC API
export interface TaskVoteCrud {
  create: TaskVoteCreate;
};

export interface TaskVoteCreate {
  action: ActionFor<RegisteredCreateAction>;
  useAction: UseActionFor<RegisteredCreateAction>;
};

function createCrud(): TaskVoteCrud {
  const crudCreateAction = createAction<RegisteredCreateAction>(
    'crud/taskVoteCreation/create',
    ["TaskVote"]
  )
  return {
    create: {
      action: crudCreateAction,
      useAction: makeUseActionFor(crudCreateAction)
    },
  }
}
