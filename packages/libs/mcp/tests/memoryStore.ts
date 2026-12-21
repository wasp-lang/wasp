import type {
  ActiveConnectionRecord,
  ConnectionRecord,
  ConnectionStore,
  McpStore,
} from "../src/node";

export function createMemoryStore(): McpStore & {
  records: { connections: Map<string, ConnectionRecord> };
} {
  const connectionMap = new Map<string, ConnectionRecord>();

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

  return {
    connections,
    records: { connections: connectionMap },
  };
}
