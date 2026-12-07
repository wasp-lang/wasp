import { prisma } from 'wasp/server'

import { slowCall } from "../../../../../src/features/slow-calls/actions"


export default async function (args, context) {
  return (slowCall as any)(args, {
    ...context,
    entities: {
    },
  })
}
