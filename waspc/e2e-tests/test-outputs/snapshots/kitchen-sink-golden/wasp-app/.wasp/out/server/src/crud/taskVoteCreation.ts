import { HttpError } from 'wasp/errors'
import { prisma } from 'wasp/server'

import { createInvalidCredentialsError } from 'wasp/server/auth/utils'
import type {
  RegisteredCreateAction,
} from 'wasp/server/crud/taskVoteCreation'

const entities = {
  TaskVote: prisma.taskVote,
}


// Create action
const _waspCreateAction: RegisteredCreateAction = ((args, context) => {
  throwIfNotAuthenticated(context)
  // Copying drops inherited fields, which Prisma would otherwise write.
  const data = { ...args }
  throwIfHasNonScalarFields(data, context.entities.TaskVote.fields)
  return context.entities.TaskVote.create({ data });
});

export async function createFn(args, context) {
  return (_waspCreateAction as any)(args, {
    ...context,
    entities,
  });
}

function throwIfHasNonScalarFields (args: object, scalarFields: object): void {
  const scalarFieldNames = Object.keys(scalarFields)
  const nonScalarFieldNames = Object.keys(args).filter(
    (fieldName) => !scalarFieldNames.includes(fieldName),
  )
  if (nonScalarFieldNames.length > 0) {
    throw new HttpError(400, `Only scalar entity fields are supported, got: ${nonScalarFieldNames.join(', ')}`)
  }
}

function throwIfNotAuthenticated (context) {
  if (!context.user) {
    throw createInvalidCredentialsError()
  }
}
