import type {
  ActiveConnectionRecord,
  ConnectionRecord,
  McpStore,
  PendingActionRecord,
} from '@wasp/lib-mcp/node'
import type { McpConnection, McpPendingAction } from 'wasp/entities'
import { prisma } from 'wasp/server'

const withAuthId = { connection: { select: { authId: true } } } as const

type PendingActionRow = McpPendingAction & {
  connection: { authId: string }
}

export function createMcpStore(): McpStore {
  return {
    connections: {
      async getConnection(id) {
        const row = await prisma.mcpConnection.findUnique({ where: { id } })
        return row ? toConnectionRecord(row) : null
      },
      async findActiveConnection(userId, clientId) {
        const row = await prisma.mcpConnection.findFirst({
          where: { authId: userId, clientId, revokedAt: null },
          orderBy: { createdAt: 'desc' },
        })
        return row ? toActiveConnectionRecord(row) : null
      },
      async listActiveConnections(userId) {
        const rows = await prisma.mcpConnection.findMany({
          where: { authId: userId, revokedAt: null },
          orderBy: { createdAt: 'desc' },
        })
        return rows.map(toActiveConnectionRecord)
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
              requireConfirmation: record.requireConfirmation,
              createdAt: record.createdAt,
            },
          })
          return { status: 'created', connection: toActiveConnectionRecord(row) }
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
            ...(scopes && { scopes: serializeScopeList(scopes) }),
            ...(requestedScopes && {
              requestedScopes: serializeScopeList(requestedScopes),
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
          include: withAuthId,
          data: {
            connectionId: record.connectionId,
            toolName: record.toolName,
            args: JSON.stringify(record.args),
            argsKey: record.argsKey,
            summary: JSON.stringify(record.summary),
            createdAt: record.createdAt,
            expiresAt: record.expiresAt,
          },
        })
        return toPendingActionRecord(row)
      },
      async getPendingAction(id) {
        const row = await prisma.mcpPendingAction.findUnique({
          where: { id },
          include: withAuthId,
        })
        return row ? toPendingActionRecord(row) : null
      },
      async findOpenPendingAction(
        connectionId,
        toolName,
        argsKey,
        now,
        approvedAfter,
      ) {
        const row = await prisma.mcpPendingAction.findFirst({
          where: {
            connectionId,
            toolName,
            argsKey,
            reportedAt: null,
            OR: [
              { expiresAt: { gt: now } },
              { approvedAt: { gt: approvedAfter } },
            ],
          },
          orderBy: [{ createdAt: 'asc' }, { id: 'asc' }],
          include: withAuthId,
        })
        return row ? toPendingActionRecord(row) : null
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
          data: { outcome: JSON.stringify(outcome) },
        })
      },
    },
  }
}

function toActiveConnectionRecord(row: McpConnection): ActiveConnectionRecord {
  return {
    ...toConnectionBase(row),
    revokedAt: null,
  }
}

function toConnectionRecord(row: McpConnection): ConnectionRecord {
  const base = toConnectionBase(row)
  return row.revokedAt
    ? { ...base, revokedAt: row.revokedAt }
    : { ...base, revokedAt: null }
}

function toConnectionBase(row: McpConnection) {
  return {
    id: row.id,
    userId: row.authId,
    clientId: row.clientId,
    clientName: row.clientName,
    scopes: parseScopeList(row.scopes),
    requestedScopes: parseScopeList(row.requestedScopes),
    requireConfirmation: row.requireConfirmation,
    refreshGeneration: row.refreshGeneration,
    createdAt: row.createdAt,
    lastUsedAt: row.lastUsedAt,
  }
}

function toPendingActionRecord(row: PendingActionRow): PendingActionRecord {
  return {
    id: row.id,
    userId: row.connection.authId,
    connectionId: row.connectionId,
    toolName: row.toolName,
    args: JSON.parse(row.args),
    argsKey: row.argsKey,
    summary: JSON.parse(row.summary),
    outcome: row.outcome === null ? null : JSON.parse(row.outcome),
    expiresAt: row.expiresAt,
    approvedAt: row.approvedAt,
    deniedAt: row.deniedAt,
    reportedAt: row.reportedAt,
    createdAt: row.createdAt,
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
    typeof error === 'object' &&
    error !== null &&
    'code' in error &&
    error.code === 'P2002'
  )
}
