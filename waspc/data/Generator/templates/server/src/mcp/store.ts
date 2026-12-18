import { Prisma } from '@prisma/client'
import type {
  ActiveConnectionRecord,
  ConnectionBase,
  ConnectionRecord,
  McpStore,
  PendingActionRecord,
} from '@wasp/lib-mcp/node'
import type { McpConnection } from 'wasp/entities'
import { prisma } from 'wasp/server'

const includeConnectionAuthId = {
  connection: { select: { authId: true } },
} as const

type PendingActionRow = Prisma.McpPendingActionGetPayload<{
  include: typeof includeConnectionAuthId
}>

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
        return row ? mapActiveConnectionRecord(row) : null
      },
      async listActiveConnections(userId) {
        const rows = await prisma.mcpConnection.findMany({
          where: { authId: userId, revokedAt: null },
          orderBy: { createdAt: 'desc' },
        })
        return rows.map(mapActiveConnectionRecord)
      },
      async createConnection(record) {
        try {
          const row = await prisma.mcpConnection.create({
            data: {
              id: record.id,
              authId: record.userId,
              clientId: record.clientId,
              clientName: record.clientName,
              scopes: serializeJson(record.scopes),
              requestedScopes: serializeJson(record.requestedScopes),
              requireConfirmation: record.requireConfirmation,
              createdAt: record.createdAt,
            },
          })
          return {
            status: 'created',
            connection: mapActiveConnectionRecord(row),
          }
        } catch (e) {
          if (isPrismaUniqueConstraintError(e)) {
            return { status: 'already_exists' }
          }
          throw e
        }
      },
      async updateConnection(id, patch) {
        const { scopes, requestedScopes, ...rest } = patch
        await prisma.mcpConnection.update({
          where: { id },
          data: {
            ...rest,
            ...(scopes && { scopes: serializeJson(scopes) }),
            ...(requestedScopes && {
              requestedScopes: serializeJson(requestedScopes),
            }),
          },
        })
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
    pendingActions: {
      async createPendingAction(record) {
        const row = await prisma.mcpPendingAction.create({
          include: includeConnectionAuthId,
          data: {
            connectionId: record.connectionId,
            toolName: record.toolName,
            args: serializeJson(record.args),
            argsHash: record.argsHash,
            summary: serializeJson(record.summary),
            createdAt: record.createdAt,
            expiresAt: record.expiresAt,
          },
        })
        return mapPendingActionRecord(row)
      },
      async getPendingAction(id) {
        const row = await prisma.mcpPendingAction.findUnique({
          where: { id },
          include: includeConnectionAuthId,
        })
        return row ? mapPendingActionRecord(row) : null
      },
      async findOpenPendingAction(
        connectionId,
        toolName,
        argsHash,
        now,
        approvedAfter,
      ) {
        const row = await prisma.mcpPendingAction.findFirst({
          where: {
            connectionId,
            toolName,
            argsHash,
            reportedAt: null,
            OR: [
              { expiresAt: { gt: now } },
              { approvedAt: { gt: approvedAfter } },
            ],
          },
          orderBy: [{ createdAt: 'asc' }, { id: 'asc' }],
          include: includeConnectionAuthId,
        })
        return row ? mapPendingActionRecord(row) : null
      },
      async markPendingActionReported(id, now) {
        const { count } = await prisma.mcpPendingAction.updateMany({
          where: { id, reportedAt: null },
          data: { reportedAt: now },
        })
        return count === 1
          ? { status: 'reported' }
          : { status: 'already_reported' }
      },
      async decidePendingAction(id, decision, now) {
        const { count } = await prisma.mcpPendingAction.updateMany({
          where: {
            id,
            approvedAt: null,
            deniedAt: null,
            expiresAt: { gt: now },
          },
          data:
            decision === 'approved' ? { approvedAt: now } : { deniedAt: now },
        })
        return count === 1 ? { status: 'decided' } : { status: 'conflict' }
      },
      async deleteExpiredPendingActions(before) {
        await prisma.mcpPendingAction.deleteMany({
          where: { expiresAt: { lt: before } },
        })
      },
      async countUndecidedPendingActions(connectionId, now) {
        return prisma.mcpPendingAction.count({
          where: {
            connectionId,
            approvedAt: null,
            deniedAt: null,
            expiresAt: { gt: now },
          },
        })
      },
      async setPendingActionOutcome(id, outcome) {
        await prisma.mcpPendingAction.update({
          where: { id },
          data: { outcome: serializeJson(outcome) },
        })
      },
    },
  }
}

function mapActiveConnectionRecord(row: McpConnection): ActiveConnectionRecord {
  return {
    ...mapConnectionBase(row),
    revokedAt: null,
  }
}

function mapConnectionRecord(row: McpConnection): ConnectionRecord {
  const base = mapConnectionBase(row)
  return row.revokedAt
    ? { ...base, revokedAt: row.revokedAt }
    : { ...base, revokedAt: null }
}

function mapConnectionBase(row: McpConnection): ConnectionBase {
  return {
    id: row.id,
    userId: row.authId,
    clientId: row.clientId,
    clientName: row.clientName,
    scopes: parseJson(row.scopes),
    requestedScopes: parseJson(row.requestedScopes),
    requireConfirmation: row.requireConfirmation,
    refreshGeneration: row.refreshGeneration,
    createdAt: row.createdAt,
    lastUsedAt: row.lastUsedAt,
  }
}

function mapPendingActionRecord(row: PendingActionRow): PendingActionRecord {
  return {
    id: row.id,
    userId: row.connection.authId,
    connectionId: row.connectionId,
    toolName: row.toolName,
    args: parseJson(row.args),
    argsHash: row.argsHash,
    summary: parseJson(row.summary),
    outcome: row.outcome === null ? null : parseJson(row.outcome),
    expiresAt: row.expiresAt,
    approvedAt: row.approvedAt,
    deniedAt: row.deniedAt,
    reportedAt: row.reportedAt,
    createdAt: row.createdAt,
  }
}

function parseJson<T>(serialized: string): T {
  return JSON.parse(serialized)
}

function serializeJson(value: unknown): string {
  return JSON.stringify(value)
}

function isPrismaUniqueConstraintError(error: unknown): boolean {
  return (
    error instanceof Prisma.PrismaClientKnownRequestError &&
    error.code === 'P2002'
  )
}
