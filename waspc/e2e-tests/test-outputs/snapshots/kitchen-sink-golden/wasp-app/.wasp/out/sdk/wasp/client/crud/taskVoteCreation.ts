import { createAction } from "../operations/actions/core.js";
import { createQuery } from "../operations/queries/core.js";
import { makeUseActionFor, makeUseQueryFor } from "./operationsHelpers.js";
import type {
    CreateActionResolved,
} from '../../server/crud/taskVoteCreation.js'

function createCrud() {
    const crudCreateAction = createAction<CreateActionResolved>(
        'crud/taskVoteCreation/create',
        ['TaskVote']
    )
    return {
        create: {
            action: crudCreateAction,
            useAction: makeUseActionFor(crudCreateAction)
        },
    }
}

// PUBLIC API
export const taskVoteCreation = createCrud();
