import type { ToolError } from "./toolErrors";

export type PendingActionSummary = PendingActionSummaryBase &
  (
    | { status: "pending" }
    | { status: "approved"; outcome: PendingActionOutcome | null }
    | { status: "denied" }
    | { status: "expired" }
  );

export type PendingActionStatus = PendingActionSummary["status"];

export type PendingActionSummaryBase = {
  id: string;
  toolName: string;
  toolTitle: string;
  summary: ActionDescription;
  args: JsonValue;
  clientName: string;
  clientHost: string;
  expiresAt: string;
};

export type PendingActionOutcome =
  | { ok: true; result: JsonValue }
  | { ok: false; error: ToolError };

export type ActionDescription = {
  title: string;
  details?: string;
};

export type JsonValue =
  | string
  | number
  | boolean
  | null
  | JsonValue[]
  | { [key: string]: JsonValue };
