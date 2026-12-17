import type { ConnectionRecord, ConnectionStore, McpStore } from "../src/node";

export function createMemoryStore(): McpStore & {
  records: { connections: Map<string, ConnectionRecord> };
} {
  const connectionMap = new Map<string, ConnectionRecord>();

  const connections: ConnectionStore = {
    async getConnection(id) {
      return connectionMap.get(id) ?? null;
    },
    async findActiveConnection(userId, clientId) {
      const newest = [...connectionMap.values()]
        .filter(
          (connection) =>
            connection.userId === userId &&
            connection.clientId === clientId &&
            !connection.revokedAt,
        )
        .sort((a, b) => b.createdAt.getTime() - a.createdAt.getTime())[0];
      return newest ?? null;
    },
    async createConnection(record) {
      if (connectionMap.has(record.id)) {
        return { status: "already_exists" };
      }
      const created: ConnectionRecord = {
        ...record,
        refreshGeneration: 0,
        revokedAt: null,
      };
      connectionMap.set(created.id, created);
      return { status: "created", connection: created };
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
        existing.revokedAt = now;
      }
    },
  };

  return {
    connections,
    records: { connections: connectionMap },
  };
}
