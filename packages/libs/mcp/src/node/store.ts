export type McpStore = {
  connections: ConnectionStore;
};

export interface ConnectionStore {
  getConnection(id: string): Promise<ConnectionRecord | null>;
  findActiveConnection(
    userId: string,
    clientId: string,
  ): Promise<ActiveConnectionRecord | null>;
  listActiveConnections(userId: string): Promise<ActiveConnectionRecord[]>;
  createConnection(
    record: NewConnectionRecord,
  ): Promise<CreateConnectionResult>;
  updateConnection(id: string, patch: ConnectionPatch): Promise<void>;
  advanceGeneration(
    id: string,
    expectedGeneration: number,
  ): Promise<AdvanceGenerationResult>;
  revokeConnection(id: string, now: Date): Promise<void>;
}

export type ConnectionBase = {
  id: string;
  userId: string;
  clientId: string;
  clientName: string;
  scopes: string[];
  requestedScopes: string[];
  refreshGeneration: number;
  createdAt: Date;
  lastUsedAt: Date | null;
};

export type ActiveConnectionRecord = ConnectionBase & {
  revokedAt: null;
};

export type RevokedConnectionRecord = ConnectionBase & {
  revokedAt: Date;
};

export type ConnectionRecord = ActiveConnectionRecord | RevokedConnectionRecord;

export type NewConnectionRecord = Omit<
  ConnectionBase,
  "lastUsedAt" | "refreshGeneration"
>;

export type ConnectionPatch = Partial<
  Pick<
    ConnectionBase,
    "clientName" | "scopes" | "requestedScopes" | "lastUsedAt"
  >
>;

export type CreateConnectionResult =
  | { status: "created"; connection: ActiveConnectionRecord }
  | { status: "already_exists" };

export type AdvanceGenerationResult =
  | { status: "advanced"; generation: number }
  | { status: "conflict" };
