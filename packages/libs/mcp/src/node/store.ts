export type ConnectionRecord = {
  id: string;
  userId: string;
  clientId: string;
  clientName: string;
  scopes: string[];
  requestedScopes: string[];
  refreshGeneration: number;
  createdAt: Date;
  lastUsedAt: Date | null;
  revokedAt: Date | null;
};

export type CreateConnectionResult =
  | { status: "created"; connection: ConnectionRecord }
  | { status: "already_exists" };

export type AdvanceGenerationResult =
  | { status: "advanced"; generation: number }
  | { status: "conflict" };

export interface ConnectionStore {
  getConnection(id: string): Promise<ConnectionRecord | null>;
  findActiveConnection(
    userId: string,
    clientId: string,
  ): Promise<ConnectionRecord | null>;
  listActiveConnections(userId: string): Promise<ConnectionRecord[]>;
  createConnection(
    record: Omit<
      ConnectionRecord,
      "lastUsedAt" | "revokedAt" | "refreshGeneration"
    >,
  ): Promise<CreateConnectionResult>;
  updateConnection(
    id: string,
    patch: Partial<
      Pick<
        ConnectionRecord,
        "clientName" | "scopes" | "requestedScopes" | "lastUsedAt"
      >
    >,
  ): Promise<void>;
  advanceGeneration(
    id: string,
    expectedGeneration: number,
  ): Promise<AdvanceGenerationResult>;
  revokeConnection(id: string, now: Date): Promise<void>;
}

export type McpStore = {
  connections: ConnectionStore;
};
