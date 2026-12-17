export type ConnectionRecord = {
  id: string;
  userId: string;
  clientId: string;
  clientName: string;
  scopes: string[];
  requestedScopes: string[];
  requireConfirmation: boolean;
  refreshGeneration: number;
  createdAt: Date;
  lastUsedAt: Date | null;
  revokedAt: Date | null;
};

export type PendingActionRecord = {
  id: string;
  userId: string;
  connectionId: string;
  toolName: string;
  args: unknown;
  argsKey: string;
  summary: { title: string; details?: string };
  outcome: unknown;
  expiresAt: Date;
  approvedAt: Date | null;
  deniedAt: Date | null;
  reportedAt: Date | null;
  createdAt: Date;
};

export type CreateConnectionResult =
  | { status: "created"; connection: ConnectionRecord }
  | { status: "already_exists" };

export type AdvanceGenerationResult =
  | { status: "advanced"; generation: number }
  | { status: "conflict" };

export type MarkPendingActionReportedResult =
  | { status: "reported" }
  | { status: "already_reported" };

export type DecidePendingActionResult =
  | { status: "decided" }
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
        | "clientName"
        | "scopes"
        | "requestedScopes"
        | "requireConfirmation"
        | "lastUsedAt"
      >
    >,
  ): Promise<void>;
  advanceGeneration(
    id: string,
    expectedGeneration: number,
  ): Promise<AdvanceGenerationResult>;
  revokeConnection(id: string, now: Date): Promise<void>;
}

export interface PendingActionStore {
  createPendingAction(
    record: Omit<
      PendingActionRecord,
      "id" | "outcome" | "approvedAt" | "deniedAt" | "reportedAt"
    >,
  ): Promise<PendingActionRecord>;
  getPendingAction(id: string): Promise<PendingActionRecord | null>;
  findOpenPendingAction(
    connectionId: string,
    toolName: string,
    argsKey: string,
    now: Date,
    approvedAfter: Date,
  ): Promise<PendingActionRecord | null>;
  markPendingActionReported(
    id: string,
    now: Date,
  ): Promise<MarkPendingActionReportedResult>;
  countUndecidedPendingActions(
    connectionId: string,
    now: Date,
  ): Promise<number>;
  decidePendingAction(
    id: string,
    decision: "approved" | "denied",
    now: Date,
  ): Promise<DecidePendingActionResult>;
  setPendingActionOutcome(id: string, outcome: unknown): Promise<void>;
  deleteExpiredPendingActions(before: Date): Promise<void>;
}

export type McpStore = {
  connections: ConnectionStore;
  pendingActions: PendingActionStore;
};
