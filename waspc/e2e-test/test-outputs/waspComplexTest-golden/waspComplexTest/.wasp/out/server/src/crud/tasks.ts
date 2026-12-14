import { prisma, HttpError } from 'wasp/server'

import { createInvalidCredentialsError } from 'wasp/auth/utils'
import type {
  GetAllQueryResolved,
  GetQueryResolved,
  CreateActionResolved,
} from 'wasp/server/crud/tasks'

const entities = {
  Task: prisma.task,
}

// Get All query
const _waspGetAllQuery: GetAllQueryResolved = ((args, context) => {
  throwIfNotAuthenticated(context)
  return context.entities.Task.findMany();
});

export async function getAllFn(args, context) {
  return (_waspGetAllQuery as any)(args, {
    ...context,
    entities,
  });
}

// Get query
const _waspGetQuery: GetQueryResolved = ((args, context) => {
  throwIfNotAuthenticated(context)
  return context.entities.Task.findUnique({ where: { id: args.id } });
});

export async function getFn(args, context) {
  return (_waspGetQuery as any)(args, {
    ...context,
    entities,
  });
}

// Create action
const _waspCreateAction: CreateActionResolved = ((args, context) => {
  throwIfNotAuthenticated(context)
  const data = { ...args }
  throwIfHasNonScalarFields(data, context.entities.Task.fields)
  return context.entities.Task.create({ data });
});

export async function createFn(args, context) {
  return (_waspCreateAction as any)(args, {
    ...context,
    entities,
  });
}



function throwIfHasNonScalarFields (args, scalarFields) {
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