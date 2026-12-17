import { HttpError } from "@wasp/lib-sdk-core";
import type {
  JsonValue,
  PendingActionStatus,
  PendingActionSummary,
  ToolError,
} from "../types";
import { createPrincipalFromConnection } from "./authenticate";
import type { AnyMcpTool, McpDescribeResult, McpPrincipal } from "./config";
import { hashSha256Hex, serializeCanonicalJson } from "./crypto";
import { normalizeToolError } from "./errors";
import { extractClientHost } from "./oauth/connections";
import type { Runtime } from "./runtime";
import type { PendingActionRecord } from "./store";
import { DAY_MS, HOUR_MS, MINUTE_MS } from "./time";
import { createOperationContext, hasScope, runTool } from "./tools";

type ActionOutcome =
  | { ok: true; result: unknown }
  | { ok: false; error: ToolError };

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

export type Confirmations<User = unknown> = ReturnType<
  typeof createConfirmations<User>
>;

export type ConfirmationAppActions = Pick<
  Confirmations,
  "getPendingAction" | "approvePendingAction" | "denyPendingAction"
>;

export function createConfirmations<User>(runtime: Runtime<User>) {
  return {
    request,
    getPendingAction,
    approvePendingAction,
    denyPendingAction,
  };

  async function request(
    tool: AnyMcpTool<User>,
    args: Record<string, unknown>,
    principal: McpPrincipal,
  ): Promise<ConfirmationEnvelope | ConfirmationError> {
    const maxArgsBytes = 16 * 1024;
    const maxUndecidedPerConnection = 20;

    const argsJson = serializeCanonicalJson(args);
    if (Buffer.byteLength(argsJson) > maxArgsBytes) {
      return {
        error: {
          code: "invalid_input",
          message: `The arguments are over ${maxArgsBytes / 1024} KB, too large to ask the user about.`,
          nextStep: "Make the change in smaller steps.",
        },
      };
    }

    const argsKey = hashSha256Hex(argsJson);
    const now = runtime.now();
    let existing = await findOpenAction(
      principal.connectionId,
      tool.name,
      argsKey,
      now,
    );

    if (existing && isSettledAction(existing, now)) {
      const reportResult =
        await runtime.pendingActions.markPendingActionReported(
          existing.id,
          now,
        );
      if (reportResult.status === "reported") {
        return createSettledEnvelope(existing, now);
      }
      // Another concurrent check-back reported it first, so treat this call as a new request.
      existing = null;
    }

    if (!existing) {
      const undecidedCount =
        await runtime.pendingActions.countUndecidedPendingActions(
          principal.connectionId,
          now,
        );
      if (undecidedCount >= maxUndecidedPerConnection) {
        return {
          error: {
            code: "rate_limited",
            message: `${maxUndecidedPerConnection} requests already wait for the user's decision.`,
            nextStep: "Ask the user to approve or deny them, then call again.",
          },
        };
      }
    }

    const action =
      existing ?? (await createActionRecord(tool, args, argsKey, principal));

    return {
      status: "confirmation_required",
      confirmUrl: runtime.urls.confirmUrl(action.id),
      actionId: action.id,
      expiresAt: action.expiresAt.toISOString(),
      message:
        "Nothing has happened yet. Share confirmUrl with the user, this runs once they approve it.",
    };
  }

  async function getPendingAction(
    userId: string,
    actionId: string,
  ): Promise<PendingActionSummary> {
    return toPendingActionSummary(await findActionForUser(userId, actionId));
  }

  async function approvePendingAction(
    userId: string,
    actionId: string,
  ): Promise<PendingActionSummary> {
    const action = await findActionForUser(userId, actionId);
    const now = runtime.now();
    const status = getPendingActionStatus(action, now);
    if (status !== "pending") {
      throw new HttpError(
        409,
        `This request is ${status} and can't be approved.`,
      );
    }

    const decisionResult = await runtime.pendingActions.decidePendingAction(
      action.id,
      "approved",
      now,
    );
    if (decisionResult.status === "conflict") {
      throw new HttpError(409, "This request was already handled.");
    }

    const outcome = serializeStorableOutcome(
      await executeApprovedAction(action).catch(
        (e): ActionOutcome => ({ ok: false, error: normalizeToolError(e) }),
      ),
    );
    await runtime.pendingActions.setPendingActionOutcome(action.id, outcome);
    return toPendingActionSummary({
      ...action,
      approvedAt: runtime.now(),
      outcome,
    });
  }

  async function denyPendingAction(
    userId: string,
    actionId: string,
  ): Promise<PendingActionSummary> {
    const action = await findActionForUser(userId, actionId);
    const now = runtime.now();
    const status = getPendingActionStatus(action, now);
    if (status !== "pending") {
      throw new HttpError(
        409,
        `This request is ${status} and can't be denied.`,
      );
    }

    const decisionResult = await runtime.pendingActions.decidePendingAction(
      action.id,
      "denied",
      now,
    );
    if (decisionResult.status === "conflict") {
      throw new HttpError(409, "This request was already handled.");
    }

    return toPendingActionSummary({ ...action, deniedAt: now });
  }

  async function createActionRecord(
    tool: AnyMcpTool<User>,
    args: Record<string, unknown>,
    argsKey: string,
    principal: McpPrincipal,
  ): Promise<PendingActionRecord> {
    const pendingActionTtlMs = 15 * MINUTE_MS;
    // Keep expired actions for a day so late visits to the confirm page still show what happened.
    const expiredActionRetentionMs = 1 * DAY_MS;

    const now = runtime.now();
    const action = await runtime.pendingActions.createPendingAction({
      userId: principal.userId,
      connectionId: principal.connectionId,
      toolName: tool.name,
      args,
      argsKey,
      summary: await describeAction(tool, args, principal),
      createdAt: now,
      expiresAt: new Date(now.getTime() + pendingActionTtlMs),
    });

    // Fire-and-forget cleanup so expired records never slow down or fail tool calls.
    runtime.pendingActions
      .deleteExpiredPendingActions(
        new Date(now.getTime() - expiredActionRetentionMs),
      )
      .catch(() => {});

    return action;
  }

  async function describeAction(
    tool: AnyMcpTool<User>,
    args: unknown,
    principal: McpPrincipal,
  ): Promise<McpDescribeResult> {
    const customDescribe =
      typeof tool.destructive === "object"
        ? tool.destructive.describe
        : undefined;
    if (customDescribe) {
      return customDescribe(
        args as never,
        await createOperationContext(runtime, principal),
      );
    }
    return {
      title: tool.title ?? tool.name,
      details: JSON.stringify(args),
    };
  }

  function findOpenAction(
    connectionId: string,
    toolName: string,
    argsKey: string,
    now: Date,
  ): Promise<PendingActionRecord | null> {
    // How long an approved action's outcome waits for the agent to check back before a repeat call starts a new request.
    const outcomeCollectionWindowMs = 1 * HOUR_MS;
    const approvedAfter = new Date(now.getTime() - outcomeCollectionWindowMs);
    return runtime.pendingActions.findOpenPendingAction(
      connectionId,
      toolName,
      argsKey,
      now,
      approvedAfter,
    );
  }

  async function findActionForUser(
    userId: string,
    actionId: string,
  ): Promise<PendingActionRecord> {
    const action = await runtime.pendingActions.getPendingAction(actionId);
    if (!action || action.userId !== userId) {
      throw new HttpError(
        404,
        "This approval link isn't valid for your account.",
      );
    }
    return action;
  }

  async function executeApprovedAction(
    action: PendingActionRecord,
  ): Promise<ActionOutcome> {
    const tool = runtime.tools.get(action.toolName);
    if (!tool) {
      return {
        ok: false,
        error: {
          code: "not_found",
          message: `The tool ${action.toolName} no longer exists.`,
        },
      };
    }

    const connection = await runtime.connections.getConnection(
      action.connectionId,
    );
    if (!connection || connection.revokedAt) {
      return {
        ok: false,
        error: {
          code: "unauthorized",
          message: "The connection that asked for this was revoked.",
        },
      };
    }

    const principal = createPrincipalFromConnection(connection);
    if (!hasScope(runtime, principal, tool.scope)) {
      return {
        ok: false,
        error: {
          code: "forbidden",
          message: `The connection no longer has the "${tool.scope}" permission.`,
        },
      };
    }

    try {
      // Args were already validated and transformed by the MCP SDK when originally called.
      const result = await runTool(
        runtime,
        tool,
        action.args as Record<string, unknown>,
        principal,
      );
      return { ok: true, result };
    } catch (e) {
      return { ok: false, error: normalizeToolError(e) };
    }
  }

  async function toPendingActionSummary(
    action: PendingActionRecord,
  ): Promise<PendingActionSummary> {
    const connection = await runtime.connections.getConnection(
      action.connectionId,
    );
    const tool = runtime.tools.get(action.toolName);

    return {
      id: action.id,
      status: getPendingActionStatus(action, runtime.now()),
      toolName: action.toolName,
      toolTitle: tool?.title ?? action.toolName,
      summary: action.summary,
      args: action.args as JsonValue,
      clientName: connection?.clientName ?? "An agent",
      clientHost: connection ? extractClientHost(connection.clientId) : "",
      expiresAt: action.expiresAt.toISOString(),
      outcome: (action.outcome as PendingActionSummary["outcome"]) ?? null,
    };
  }
}

function getPendingActionStatus(
  action: PendingActionRecord,
  now: Date,
): PendingActionStatus {
  if (action.approvedAt) {
    return "approved";
  }
  if (action.deniedAt) {
    return "denied";
  }
  if (action.expiresAt <= now) {
    return "expired";
  }
  return "pending";
}

function isStuckAction(action: PendingActionRecord, now: Date): boolean {
  // An approved action still without an outcome after this timeout means the server stopped mid-run.
  const approvedRunTimeoutMs = 5 * MINUTE_MS;
  return (
    action.approvedAt !== null &&
    action.outcome === null &&
    now.getTime() - action.approvedAt.getTime() >= approvedRunTimeoutMs
  );
}

function isSettledAction(action: PendingActionRecord, now: Date): boolean {
  const status = getPendingActionStatus(action, now);
  return (
    status === "denied" ||
    status === "expired" ||
    (status === "approved" &&
      (action.outcome !== null || isStuckAction(action, now)))
  );
}

function createSettledEnvelope(
  action: PendingActionRecord,
  now: Date,
): ConfirmationEnvelope | ConfirmationError {
  switch (getPendingActionStatus(action, now)) {
    case "approved": {
      if (action.outcome === null) {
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
      const outcome = action.outcome as ActionOutcome;
      if (!outcome.ok) {
        return { error: outcome.error };
      }
      return {
        status: "completed",
        result: outcome.result,
        actionId: action.id,
        message: "The user approved this in the app, and it's done.",
      };
    }
    case "denied":
      return {
        status: "denied",
        actionId: action.id,
        message: "The user denied this. Nothing changed.",
      };
    case "expired":
    default:
      return {
        status: "expired",
        actionId: action.id,
        message:
          "The approval expired before the user decided. Nothing changed, call the tool again if it's still wanted.",
      };
  }
}

function serializeStorableOutcome(outcome: ActionOutcome): ActionOutcome {
  try {
    return JSON.parse(JSON.stringify(outcome)) as ActionOutcome;
  } catch {
    return {
      ok: false,
      error: {
        code: "internal",
        message: "It ran, but its result couldn't be saved.",
      },
    };
  }
}
