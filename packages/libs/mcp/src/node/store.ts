import type {
  ActionDescription,
  PendingActionOutcome,
} from "../pendingActions";

export type McpStore = {
  connections: ConnectionStore;
  pendingActions: PendingActionStore;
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

export interface PendingActionStore {
  createPendingAction(
    record: NewPendingActionRecord,
  ): Promise<PendingActionRecord>;
  getPendingAction(id: string): Promise<PendingActionRecord | null>;
  findOpenPendingAction(
    connectionId: string,
    toolName: string,
    argsHash: string,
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
  setPendingActionOutcome(
    id: string,
    outcome: PendingActionOutcome,
  ): Promise<void>;
  deleteExpiredPendingActions(before: Date): Promise<void>;
}

export type ConnectionBase = {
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
    | "clientName"
    | "scopes"
    | "requestedScopes"
    | "requireConfirmation"
    | "lastUsedAt"
  >
>;

export type PendingActionRecord = {
  id: string;
  userId: string;
  connectionId: string;
  toolName: string;
  args: unknown;
  argsHash: string;
  summary: ActionDescription;
  outcome: PendingActionOutcome | null;
  expiresAt: Date;
  approvedAt: Date | null;
  deniedAt: Date | null;
  reportedAt: Date | null;
  createdAt: Date;
};

export type NewPendingActionRecord = Omit<
  PendingActionRecord,
  "id" | "outcome" | "approvedAt" | "deniedAt" | "reportedAt"
>;

export type CreateConnectionResult =
  | { status: "created"; connection: ActiveConnectionRecord }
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
