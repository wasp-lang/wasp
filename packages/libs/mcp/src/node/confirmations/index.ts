import type {
  InputRequiredResult,
  ServerContext,
} from "@modelcontextprotocol/server";
import { HttpError } from "@wasp/lib-sdk-core";
import type { PendingActionSummary } from "../../pendingActions";
import type { AnyMcpTool, McpPrincipal } from "../config";
import {
  makeConnectionId,
  type ActionId,
  type ArgsHash,
  type ConnectionId,
  type UserId,
} from "../ids";
import type { McpRuntime } from "../runtime";
import type { PendingActionRecord } from "../store";
import { DAY_MS, HOUR_MS, MINUTE_MS } from "../time";
import { hashArgs, serializeCanonicalJson } from "./canonicalJson";
import {
  canClientOpenUrls,
  createElicitationRequest,
  createRequestStateVerifier,
  resumeConfirmation,
} from "./elicitation";
import { describeAction, executeApprovedAction } from "./execution";
import {
  createPendingEnvelope,
  createSettledEnvelope,
  getPendingActionState,
  isSettledState,
  summarizePendingAction,
  type ConfirmationEnvelope,
  type ConfirmationError,
} from "./state";

export type { ConfirmationEnvelope } from "./state";

export type Confirmations<User = unknown> = ReturnType<
  typeof createConfirmations<User>
>;

const MAX_ARGS_BYTES = 16 * 1024;
const MAX_UNDECIDED_PER_CONNECTION = 20;
export const PENDING_ACTION_TTL_MS = 15 * MINUTE_MS;
// Keep expired actions for a day so late visits to the confirm page still show what happened.
const EXPIRED_ACTION_RETENTION_MS = 1 * DAY_MS;
const OUTCOME_COLLECTION_WINDOW_MS = 1 * HOUR_MS;

export function createConfirmations<User>(runtime: McpRuntime<User>) {
  return {
    createRequestStateVerifier: (principal: McpPrincipal) =>
      createRequestStateVerifier(runtime, principal),
    requestConfirmation: (
      tool: AnyMcpTool<User>,
      args: Record<string, unknown>,
      principal: McpPrincipal,
      context: ServerContext,
    ) => requestConfirmation(runtime, tool, args, principal, context),
    resumeConfirmation: (
      tool: AnyMcpTool<User>,
      principal: McpPrincipal,
      context: ServerContext,
    ) => resumeConfirmation(runtime, tool, principal, context),
    getPendingAction: (userId: UserId, actionId: ActionId) =>
      getPendingAction(runtime, userId, actionId),
    approvePendingAction: (userId: UserId, actionId: ActionId) =>
      approvePendingAction(runtime, userId, actionId),
    denyPendingAction: (userId: UserId, actionId: ActionId) =>
      denyPendingAction(runtime, userId, actionId),
  };
}

async function requestConfirmation<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  args: Record<string, unknown>,
  principal: McpPrincipal,
  context: ServerContext,
): Promise<ConfirmationEnvelope | ConfirmationError | InputRequiredResult> {
  const argsJson = serializeCanonicalJson(args);
  if (Buffer.byteLength(argsJson) > MAX_ARGS_BYTES) {
    return {
      error: {
        code: "invalid_input",
        message: `The arguments are over ${MAX_ARGS_BYTES / 1024} KB, too large to ask the user about.`,
        nextStep: "Make the change in smaller steps.",
      },
    };
  }

  const argsHash = hashArgs(argsJson);
  const now = runtime.now();
  let existing = await findOpenAction(
    runtime,
    makeConnectionId(principal.connectionId),
    tool.name,
    argsHash,
    now,
  );

  if (existing) {
    const settled = await tryReportSettledAction(runtime, existing, now);
    if (settled) {
      return settled;
    }
    if (isSettledState(getPendingActionState(existing, now), now)) {
      // Another concurrent check-back reported it first, so treat this call as a new request.
      existing = null;
    }
  }

  if (!existing) {
    const limitError = await checkPendingLimit(
      runtime,
      principal.connectionId,
      now,
    );
    if (limitError) {
      return limitError;
    }
  }

  const action =
    existing ??
    (await createActionRecord(runtime, tool, args, argsHash, principal));

  const isElicitationEnabled = runtime.config.enableElicitation ?? true;
  if (isElicitationEnabled && canClientOpenUrls(context)) {
    return createElicitationRequest(runtime, tool, action, principal, context);
  }

  return createPendingEnvelope(
    runtime,
    action,
    "Nothing has happened yet. Share confirmUrl with the user. Once they approve it, call this tool again with the same arguments to get the result.",
  );
}

async function getPendingAction<User>(
  runtime: McpRuntime<User>,
  userId: UserId,
  actionId: ActionId,
): Promise<PendingActionSummary> {
  const action = await findActionForUser(runtime, userId, actionId);
  return summarizePendingAction(runtime, action);
}

async function approvePendingAction<User>(
  runtime: McpRuntime<User>,
  userId: UserId,
  actionId: ActionId,
): Promise<PendingActionSummary> {
  const { action } = await claimPendingActionDecision(
    runtime,
    userId,
    actionId,
    "approved",
  );
  const outcome = await executeApprovedAction(runtime, action);
  await runtime.pendingActions.setPendingActionOutcome(action.id, outcome);
  return summarizePendingAction(runtime, {
    ...action,
    approvedAt: runtime.now(),
    outcome,
  });
}

async function denyPendingAction<User>(
  runtime: McpRuntime<User>,
  userId: UserId,
  actionId: ActionId,
): Promise<PendingActionSummary> {
  const { action, decidedAt } = await claimPendingActionDecision(
    runtime,
    userId,
    actionId,
    "denied",
  );
  return summarizePendingAction(runtime, { ...action, deniedAt: decidedAt });
}

async function claimPendingActionDecision<User>(
  runtime: McpRuntime<User>,
  userId: UserId,
  actionId: ActionId,
  decision: "approved" | "denied",
): Promise<{ action: PendingActionRecord; decidedAt: Date }> {
  const action = await findActionForUser(runtime, userId, actionId);
  const now = runtime.now();
  const state = getPendingActionState(action, now);
  if (state.status !== "pending") {
    throw new HttpError(
      409,
      `This request is ${state.status} and can't be ${decision}.`,
    );
  }

  const decisionResult = await runtime.pendingActions.decidePendingAction(
    action.id,
    decision,
    now,
  );
  if (decisionResult.status === "conflict") {
    throw new HttpError(409, "This request was already handled.");
  }

  return { action, decidedAt: now };
}

async function tryReportSettledAction<User>(
  runtime: McpRuntime<User>,
  action: PendingActionRecord,
  now: Date,
): Promise<ConfirmationEnvelope | ConfirmationError | null> {
  const state = getPendingActionState(action, now);
  if (!isSettledState(state, now)) {
    return null;
  }
  const reportResult = await runtime.pendingActions.markPendingActionReported(
    action.id,
    now,
  );
  if (reportResult.status !== "reported") {
    return null;
  }
  return createSettledEnvelope(action.id, state);
}

async function checkPendingLimit<User>(
  runtime: McpRuntime<User>,
  connectionId: string,
  now: Date,
): Promise<ConfirmationError | null> {
  const undecidedCount =
    await runtime.pendingActions.countUndecidedPendingActions(
      connectionId,
      now,
    );
  if (undecidedCount < MAX_UNDECIDED_PER_CONNECTION) {
    return null;
  }
  return {
    error: {
      code: "rate_limited",
      message: `${MAX_UNDECIDED_PER_CONNECTION} requests already wait for the user's decision.`,
      nextStep: "Ask the user to approve or deny them, then call again.",
    },
  };
}

async function createActionRecord<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  args: Record<string, unknown>,
  argsHash: ArgsHash,
  principal: McpPrincipal,
): Promise<PendingActionRecord> {
  const now = runtime.now();
  const action = await runtime.pendingActions.createPendingAction({
    userId: principal.userId,
    connectionId: principal.connectionId,
    toolName: tool.name,
    args,
    argsHash,
    summary: await describeAction(runtime, tool, args, principal),
    createdAt: now,
    expiresAt: new Date(now.getTime() + PENDING_ACTION_TTL_MS),
  });

  // Fire-and-forget cleanup so expired records never slow down or fail tool calls.
  runtime.pendingActions
    .deleteExpiredPendingActions(
      new Date(now.getTime() - EXPIRED_ACTION_RETENTION_MS),
    )
    .catch(() => {});

  return action;
}

function findOpenAction<User>(
  runtime: McpRuntime<User>,
  connectionId: ConnectionId,
  toolName: string,
  argsHash: ArgsHash,
  now: Date,
): Promise<PendingActionRecord | null> {
  const approvedAfter = new Date(now.getTime() - OUTCOME_COLLECTION_WINDOW_MS);
  return runtime.pendingActions.findOpenPendingAction(
    connectionId,
    toolName,
    argsHash,
    now,
    approvedAfter,
  );
}

async function findActionForUser<User>(
  runtime: McpRuntime<User>,
  userId: UserId,
  actionId: ActionId,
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
