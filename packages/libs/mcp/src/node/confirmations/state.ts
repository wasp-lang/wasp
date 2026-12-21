import type {
  JsonValue,
  PendingActionOutcome,
  PendingActionSummary,
  PendingActionSummaryBase,
} from "../../pendingActions";
import type { ToolError } from "../../toolErrors";
import { extractClientHost } from "../oauth/cimd";
import type { McpRuntime, McpRuntimeBase } from "../runtime";
import type { PendingActionRecord } from "../store";
import { MINUTE_MS } from "../time";

export const CONFIRMATION_STATUSES = [
  "completed",
  "confirmation_required",
  "denied",
  "expired",
] as const;

export type ConfirmationEnvelope =
  | {
      status: "completed";
      result: unknown;
      actionId?: string;
      message?: string;
    }
  | {
      status: "confirmation_required";
      confirmUrl: string;
      actionId: string;
      expiresAt: string;
      message: string;
    }
  | {
      status: "denied";
      actionId: string;
      message: string;
    }
  | {
      status: "expired";
      actionId: string;
      message: string;
    };

export type ConfirmationError = { error: ToolError };

export type PendingActionState =
  | { status: "pending" }
  | {
      status: "approved";
      approvedAt: Date;
      outcome: PendingActionOutcome | null;
    }
  | { status: "denied"; deniedAt: Date }
  | { status: "expired" };

export type SettledActionState = Exclude<
  PendingActionState,
  { status: "pending" }
>;

export function getPendingActionState(
  action: PendingActionRecord,
  now: Date,
): PendingActionState {
  if (action.approvedAt) {
    return {
      status: "approved",
      approvedAt: action.approvedAt,
      outcome: action.outcome,
    };
  }
  if (action.deniedAt) {
    return { status: "denied", deniedAt: action.deniedAt };
  }
  if (action.expiresAt <= now) {
    return { status: "expired" };
  }
  return { status: "pending" };
}

export function isSettledState(
  state: PendingActionState,
  now: Date,
): state is SettledActionState {
  // An approved action still without an outcome after this timeout means the server stopped mid-run.
  const approvedRunTimeoutMs = 5 * MINUTE_MS;
  switch (state.status) {
    case "pending":
      return false;
    case "denied":
    case "expired":
      return true;
    case "approved":
      return (
        state.outcome !== null ||
        now.getTime() - state.approvedAt.getTime() >= approvedRunTimeoutMs
      );
  }
}

export function createPendingEnvelope(
  runtime: McpRuntimeBase,
  action: PendingActionRecord,
  message: string,
): ConfirmationEnvelope {
  return {
    status: "confirmation_required",
    confirmUrl: runtime.urls.confirmUrl(action.id),
    actionId: action.id,
    expiresAt: action.expiresAt.toISOString(),
    message,
  };
}

export function createSettledEnvelope(
  actionId: string,
  state: SettledActionState,
): ConfirmationEnvelope | ConfirmationError {
  switch (state.status) {
    case "approved": {
      if (state.outcome === null) {
        return {
          error: {
            code: "unknown_outcome",
            message:
              "The user approved this, but the server stopped while running it, so it may or may not have happened.",
            nextStep:
              "Check whether it happened before calling the tool again.",
          },
        };
      }
      if (!state.outcome.ok) {
        return { error: state.outcome.error };
      }
      return {
        status: "completed",
        result: state.outcome.result,
        actionId,
        message: "The user approved this in the app, and it's done.",
      };
    }
    case "denied":
      return {
        status: "denied",
        actionId,
        message: "The user denied this. Nothing changed.",
      };
    case "expired":
      return {
        status: "expired",
        actionId,
        message:
          "The approval expired before the user decided. Nothing changed, call the tool again if it's still wanted.",
      };
  }
}

export async function summarizePendingAction<User>(
  runtime: McpRuntime<User>,
  action: PendingActionRecord,
): Promise<PendingActionSummary> {
  const connection = await runtime.connections.getConnection(
    action.connectionId,
  );
  const tool = runtime.tools.get(action.toolName);
  const state = getPendingActionState(action, runtime.now());
  const base: PendingActionSummaryBase = {
    id: action.id,
    toolName: action.toolName,
    toolTitle: tool?.title ?? action.toolName,
    summary: action.summary,
    args: action.args as JsonValue,
    clientName: connection?.clientName ?? "An agent",
    clientHost: connection ? extractClientHost(connection.clientId) : "",
    expiresAt: action.expiresAt.toISOString(),
  };

  if (state.status === "approved") {
    return {
      ...base,
      status: "approved",
      outcome: state.outcome,
    };
  }
  return {
    ...base,
    status: state.status,
  };
}
