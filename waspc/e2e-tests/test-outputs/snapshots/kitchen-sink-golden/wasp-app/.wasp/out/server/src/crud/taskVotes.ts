import { HttpError } from 'wasp/errors'
import { prisma } from 'wasp/server'

import { createInvalidCredentialsError } from 'wasp/server/auth/utils'
import type {
  RegisteredGetAllQuery,
} from 'wasp/server/crud/taskVotes'

const entities = {
  TaskVote: prisma.taskVote,
}

// Get All query
const _waspGetAllQuery: RegisteredGetAllQuery = ((_args, context) => {
  throwIfNotAuthenticated(context)
  return context.entities.TaskVote.findMany();
});

export async function getAllFn(args, context) {
  return (_waspGetAllQuery as any)(args, {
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
