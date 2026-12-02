// An McpStore that keeps everything in memory. For tests and local experiments:
// it loses all connections when the process exits.
import type { ConnectionRecord, ConnectionStore } from "./store";

export function createMemoryStore(): {
  connections: ConnectionStore;
  /** Read-only view of the stored records, for tests. */
  readonly records: {
    connections: Map<string, ConnectionRecord>;
  };
} {
  const connections = new Map<string, ConnectionRecord>();
  const copy = <T>(record: T | undefined): T | null =>
    record ? { ...record } : null;

  const connectionStore: ConnectionStore = {
    async getConnection(id) {
      return copy(connections.get(id));
    },
    async findActiveConnection(userId, clientId) {
      const newest = [...connections.values()]
        .filter(
          (c) => c.userId === userId && c.clientId === clientId && !c.revokedAt,
        )
        .sort((a, b) => b.createdAt.getTime() - a.createdAt.getTime())[0];
      return copy(newest);
    },
    async createConnection(record) {
      if (connections.has(record.id)) return null;
      const connection: ConnectionRecord = {
        ...record,
        refreshGeneration: 0,
        revokedAt: null,
      };
      connections.set(connection.id, connection);
      return { ...connection };
    },
    async advanceGeneration(id, from) {
      const connection = connections.get(id);
      if (
        !connection ||
        connection.revokedAt ||
        connection.refreshGeneration !== from
      )
        return false;
      connection.refreshGeneration = from + 1;
      return true;
    },
    async revokeConnection(id, now) {
      const connection = connections.get(id);
      if (connection && !connection.revokedAt) connection.revokedAt = now;
    },
  };

  return {
    connections: connectionStore,
    records: { connections },
  };
}
