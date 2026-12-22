import { randomUUID } from "node:crypto";
import type {
  ActiveConnectionRecord,
  ConnectionRecord,
  ConnectionStore,
  McpStore,
  PendingActionRecord,
  PendingActionStore,
} from "../src/node";

export function createMemoryStore(): McpStore & {
  records: {
    connections: Map<string, ConnectionRecord>;
    pendingActions: Map<string, PendingActionRecord>;
  };
} {
  const connectionMap = new Map<string, ConnectionRecord>();
  const pendingActionMap = new Map<string, PendingActionRecord>();

  const connections: ConnectionStore = {
    async getConnection(id) {
      return connectionMap.get(id) ?? null;
    },
    async findActiveConnection(userId, clientId) {
      const active = await connections.listActiveConnections(userId);
      return (
        active.find((connection) => connection.clientId === clientId) ?? null
      );
    },
    async listActiveConnections(userId) {
      return [...connectionMap.values()]
        .filter(
          (connection): connection is ActiveConnectionRecord =>
            connection.userId === userId && connection.revokedAt === null,
        )
        .sort((a, b) => b.createdAt.getTime() - a.createdAt.getTime())
        .map((connection) => ({ ...connection }));
    },
    async createConnection(record) {
      if (connectionMap.has(record.id)) {
        return { status: "already_exists" };
      }
      const created: ActiveConnectionRecord = {
        ...record,
        refreshGeneration: 0,
        lastUsedAt: null,
        revokedAt: null,
      };
      connectionMap.set(created.id, created);
      return { status: "created", connection: created };
    },
    async updateConnection(id, patch) {
      const existing = connectionMap.get(id);
      if (existing) {
        Object.assign(existing, patch);
      }
    },
    async advanceGeneration(id, expectedGeneration) {
      const existing = connectionMap.get(id);
      if (
        !existing ||
        existing.revokedAt ||
        existing.refreshGeneration !== expectedGeneration
      ) {
        return { status: "conflict" };
      }
      const nextGeneration = expectedGeneration + 1;
      existing.refreshGeneration = nextGeneration;
      return { status: "advanced", generation: nextGeneration };
    },
    async revokeConnection(id, now) {
      const existing = connectionMap.get(id);
      if (existing && !existing.revokedAt) {
        connectionMap.set(id, { ...existing, revokedAt: now });
      }
    },
  };

  const pendingActions: PendingActionStore = {
    async createPendingAction(record) {
      const action: PendingActionRecord = {
        ...record,
        id: randomUUID(),
        outcome: null,
        approvedAt: null,
        deniedAt: null,
        reportedAt: null,
      };
      pendingActionMap.set(action.id, action);
      return { ...action };
    },
    async getPendingAction(id) {
      const action = pendingActionMap.get(id);
      return action ? { ...action } : null;
    },
    async findOpenPendingAction(
      connectionId,
      toolName,
      argsHash,
      now,
      approvedAfter,
    ) {
      const matches = [...pendingActionMap.values()]
        .filter(
          (action) =>
            action.connectionId === connectionId &&
            action.toolName === toolName &&
            action.argsHash === argsHash &&
            !action.reportedAt &&
            (action.expiresAt > now ||
              (action.approvedAt !== null &&
                action.approvedAt > approvedAfter)),
        )
        .sort(
          (a, b) =>
            a.createdAt.getTime() - b.createdAt.getTime() ||
            a.id.localeCompare(b.id),
        );
      return matches[0] ? { ...matches[0] } : null;
    },
    async markPendingActionReported(id, now) {
      const action = pendingActionMap.get(id);
      if (!action || action.reportedAt) {
        return { status: "already_reported" };
      }
      action.reportedAt = now;
      return { status: "reported" };
    },
    async decidePendingAction(id, decision, now) {
      const action = pendingActionMap.get(id);
      if (
        !action ||
        action.approvedAt ||
        action.deniedAt ||
        action.expiresAt <= now
      ) {
        return { status: "conflict" };
      }
      if (decision === "approved") {
        action.approvedAt = now;
      } else {
        action.deniedAt = now;
      }
      return { status: "decided" };
    },
    async deleteExpiredPendingActions(before) {
      for (const [id, action] of pendingActionMap) {
        if (action.expiresAt < before) {
          pendingActionMap.delete(id);
        }
      }
    },
    async countUndecidedPendingActions(connectionId, now) {
      return [...pendingActionMap.values()].filter(
        (action) =>
          action.connectionId === connectionId &&
          !action.approvedAt &&
          !action.deniedAt &&
          action.expiresAt > now,
      ).length;
    },
    async setPendingActionOutcome(id, outcome) {
      const action = pendingActionMap.get(id);
      if (action) {
        action.outcome = outcome;
      }
    },
  };

  return {
    connections,
    pendingActions,
    records: { connections: connectionMap, pendingActions: pendingActionMap },
  };
}
