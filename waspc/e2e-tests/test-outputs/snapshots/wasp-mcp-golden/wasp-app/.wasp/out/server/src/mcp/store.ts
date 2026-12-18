import { Prisma } from '@prisma/client'
import type { ConnectionRecord, McpStore } from '@wasp/lib-mcp/node'
import type { McpConnection } from 'wasp/entities'
import { prisma } from 'wasp/server'

export function createMcpStore(): McpStore {
  return {
    connections: {
      async getConnection(id) {
        const row = await prisma.mcpConnection.findUnique({ where: { id } })
        return row ? mapConnectionRecord(row) : null
      },
      async findActiveConnection(userId, clientId) {
        const row = await prisma.mcpConnection.findFirst({
          where: { authId: userId, clientId, revokedAt: null },
          orderBy: { createdAt: 'desc' },
        })
        return row ? mapConnectionRecord(row) : null
      },
      async createConnection(record) {
        try {
          const row = await prisma.mcpConnection.create({
            data: {
              id: record.id,
              authId: record.userId,
              clientId: record.clientId,
              clientName: record.clientName,
              scopes: serializeScopeList(record.scopes),
              requestedScopes: serializeScopeList(record.requestedScopes),
              createdAt: record.createdAt,
            },
          })
          return { status: 'created', connection: mapConnectionRecord(row) }
        } catch (e) {
          if (isPrismaUniqueConstraintError(e)) {
            return { status: 'already_exists' }
          }
          throw e
        }
      },
      async advanceGeneration(id, expectedGeneration) {
        const { count } = await prisma.mcpConnection.updateMany({
          where: { id, refreshGeneration: expectedGeneration, revokedAt: null },
          data: { refreshGeneration: { increment: 1 } },
        })
        if (count !== 1) {
          return { status: 'conflict' }
        }
        return { status: 'advanced', generation: expectedGeneration + 1 }
      },
      async revokeConnection(id, now) {
        await prisma.mcpConnection.updateMany({
          where: { id, revokedAt: null },
          data: { revokedAt: now },
        })
      },
    },
  }
}

function mapConnectionRecord(row: McpConnection): ConnectionRecord {
  return {
    id: row.id,
    userId: row.authId,
    clientId: row.clientId,
    clientName: row.clientName,
    scopes: parseScopeList(row.scopes),
    requestedScopes: parseScopeList(row.requestedScopes),
    refreshGeneration: row.refreshGeneration,
    createdAt: row.createdAt,
    revokedAt: row.revokedAt,
  }
}

function parseScopeList(serialized: string): string[] {
  return JSON.parse(serialized)
}

function serializeScopeList(scopes: string[]): string {
  return JSON.stringify(scopes)
}

function isPrismaUniqueConstraintError(error: unknown): boolean {
  return (
    error instanceof Prisma.PrismaClientKnownRequestError &&
    error.code === 'P2002'
  )
}
