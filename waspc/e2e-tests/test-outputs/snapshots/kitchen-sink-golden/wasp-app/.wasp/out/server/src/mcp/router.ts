import express from 'express'
import { HttpError } from 'wasp/errors'
import { prisma } from 'wasp/server'
import auth from 'wasp/server/core/auth'
import { mcp } from './index.js'

export const mcpRouter = mcp.router

export const mcpAppRouter = express.Router()
mcpAppRouter.use(auth)
mcpAppRouter.use(mcp.createAppRouter({ getUserId: getAuthId }))

async function getAuthId(req: express.Request): Promise<string> {
  if (!req.user) {
    throw new HttpError(401)
  }
  const authRecord = await prisma.auth.findUnique({
    where: { userId: req.user.id },
    select: { id: true },
  })
  if (!authRecord) {
    throw new HttpError(401)
  }
  return authRecord.id
}
