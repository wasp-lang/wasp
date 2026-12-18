export type McpStore = {
  connections: ConnectionStore;
};

export interface ConnectionStore {
  getConnection(id: string): Promise<ConnectionRecord | null>;
  findActiveConnection(
    userId: string,
    clientId: string,
  ): Promise<ConnectionRecord | null>;
  createConnection(
    record: NewConnectionRecord,
  ): Promise<CreateConnectionResult>;
  advanceGeneration(
    id: string,
    expectedGeneration: number,
  ): Promise<AdvanceGenerationResult>;
  revokeConnection(id: string, now: Date): Promise<void>;
}

export type ConnectionRecord = {
  id: string;
  userId: string;
  clientId: string;
  clientName: string;
  scopes: string[];
  requestedScopes: string[];
  refreshGeneration: number;
  createdAt: Date;
  revokedAt: Date | null;
};

export type NewConnectionRecord = Omit<
  ConnectionRecord,
  "revokedAt" | "refreshGeneration"
>;

export type CreateConnectionResult =
  | { status: "created"; connection: ConnectionRecord }
  | { status: "already_exists" };

export type AdvanceGenerationResult =
  | { status: "advanced"; generation: number }
  | { status: "conflict" };
