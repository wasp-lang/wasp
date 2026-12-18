import {
  CLIENT_CAPABILITIES_META_KEY,
  createRequestStateCodec,
  inputRequired,
  inputResponse,
  type ClientCapabilities,
  type InputRequiredResult,
  type ServerContext,
} from "@modelcontextprotocol/server";
import { HttpError } from "@wasp/lib-sdk-core";
import type {
  JsonValue,
  PendingActionOutcome,
  PendingActionSummary,
  ToolError,
} from "../types";
import { createPrincipalFromConnection } from "./authenticate";
import type { AnyMcpTool, McpDescribeResult, McpPrincipal } from "./config";
import { serializeCanonicalJson } from "./crypto";
import { McpToolError, normalizeToolError } from "./errors";
import {
  asConnectionId,
  hashArgs,
  type ActionId,
  type ArgsHash,
  type ConnectionId,
  type UserId,
} from "./ids";
import { extractClientHost } from "./oauth/connections";
import type { Runtime } from "./runtime";
import type { ActionOutcome, PendingActionRecord } from "./store";
import { DAY_MS, HOUR_MS, MINUTE_MS, SECOND_MS } from "./time";
import { createOperationContext, hasScope, runTool } from "./tools";

const PENDING_ACTION_TTL_MS = 15 * MINUTE_MS;

type ConfirmationState = {
  actionId: string;
  tool: string;
  waits: number;
};

type PendingActionState =
  | { status: "pending" }
  | { status: "approved"; approvedAt: Date; outcome: ActionOutcome | null }
  | { status: "denied"; deniedAt: Date }
  | { status: "expired" };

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
  const isElicitationEnabled = runtime.config.enableElicitation ?? true;
  const waitMs = runtime.confirmationPolling?.waitMs ?? 20 * SECOND_MS;
  const pollMs = runtime.confirmationPolling?.pollMs ?? 1 * SECOND_MS;
  const maxWaits = runtime.confirmationPolling?.maxWaits ?? 8;

  return {
    createVerifier,
    request,
    resume,
    getPendingAction,
    approvePendingAction,
    denyPendingAction,
  };

  function createVerifier(principal: McpPrincipal) {
    return createStateCodec(principal).verify;
  }

  async function request(
    tool: AnyMcpTool<User>,
    args: Record<string, unknown>,
    principal: McpPrincipal,
    context: ServerContext,
  ): Promise<ConfirmationEnvelope | ConfirmationError | InputRequiredResult> {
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

    const argsKey = hashArgs(argsJson);
    const now = runtime.now();
    let existing = await findOpenAction(
      asConnectionId(principal.connectionId),
      tool.name,
      argsKey,
      now,
    );

    if (existing) {
      const state = toPendingActionState(existing, now);
      if (isSettledState(state, now)) {
        const reportResult =
          await runtime.pendingActions.markPendingActionReported(
            existing.id,
            now,
          );
        if (reportResult.status === "reported") {
          return createSettledEnvelope(existing.id, state);
        }
        // Another concurrent check-back reported it first, so treat this call as a new request.
        existing = null;
      }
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

    if (isElicitationEnabled && canClientOpenUrls(context)) {
      const appLabel = runtime.config.title ?? runtime.config.name;
      return inputRequired({
        inputRequests: {
          confirm: inputRequired.elicitUrl({
            url: runtime.urls.confirmUrl(action.id),
            message: `Approve in ${appLabel}: ${action.summary.title}`,
          }),
        },
        requestState: await createStateCodec(principal).mint(
          { actionId: action.id, tool: tool.name, waits: 0 },
          context,
        ),
      });
    }

    return createPendingEnvelope(
      action,
      "Nothing has happened yet. Share confirmUrl with the user, this runs once they approve it.",
    );
  }

  async function resume(
    tool: AnyMcpTool<User>,
    principal: McpPrincipal,
    context: ServerContext,
  ): Promise<
    ConfirmationEnvelope | ConfirmationError | InputRequiredResult | undefined
  > {
    const state = context.mcpReq.requestState<ConfirmationState>();
    if (!state) {
      return undefined;
    }
    if (state.tool !== tool.name) {
      throw new McpToolError(
        "invalid_input",
        "This retry doesn't match the call that started it.",
        "Call the tool again.",
      );
    }

    let action = await findActionForPrincipal(principal, state.actionId);
    const answer = inputResponse(context.mcpReq.inputResponses, "confirm");
    const isPending =
      toPendingActionState(action, runtime.now()).status === "pending";

    if (isPending && answer.kind === "elicit" && answer.action === "decline") {
      // Withdraw the request when the user declines to open the page so the link cannot be used later.
      await runtime.pendingActions.decidePendingAction(
        action.id,
        "denied",
        runtime.now(),
      );
      action =
        (await runtime.pendingActions.getPendingAction(action.id)) ?? action;
    } else if (
      isPending &&
      answer.kind === "elicit" &&
      answer.action === "cancel"
    ) {
      return createPendingEnvelope(
        action,
        "The user dismissed the prompt, so nothing has happened yet. Share confirmUrl with the user, this runs once they approve it.",
      );
    }

    action = await waitForDecision(action, context.mcpReq.signal);
    const now = runtime.now();
    const actionState = toPendingActionState(action, now);
    if (isSettledState(actionState, now)) {
      await runtime.pendingActions.markPendingActionReported(action.id, now);
      return createSettledEnvelope(action.id, actionState);
    }
    if (state.waits + 1 >= maxWaits) {
      return createPendingEnvelope(
        action,
        "The user hasn't decided yet, so nothing has happened. Share confirmUrl with the user, this runs once they approve it.",
      );
    }
    // State-only retry lets the client continue waiting without re-prompting the user.
    return inputRequired({
      requestState: await createStateCodec(principal).mint(
        { ...state, waits: state.waits + 1 },
        context,
      ),
    });
  }

  async function getPendingAction(
    userId: UserId,
    actionId: ActionId,
  ): Promise<PendingActionSummary> {
    return toPendingActionSummary(await findActionForUser(userId, actionId));
  }

  async function approvePendingAction(
    userId: UserId,
    actionId: ActionId,
  ): Promise<PendingActionSummary> {
    const action = await findActionForUser(userId, actionId);
    const now = runtime.now();
    const state = toPendingActionState(action, now);
    if (state.status !== "pending") {
      throw new HttpError(
        409,
        `This request is ${state.status} and can't be approved.`,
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
    userId: UserId,
    actionId: ActionId,
  ): Promise<PendingActionSummary> {
    const action = await findActionForUser(userId, actionId);
    const now = runtime.now();
    const state = toPendingActionState(action, now);
    if (state.status !== "pending") {
      throw new HttpError(
        409,
        `This request is ${state.status} and can't be denied.`,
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

  function createStateCodec(principal: McpPrincipal) {
    return createRequestStateCodec<ConfirmationState>({
      key: runtime.requestStateKey,
      ttlSeconds: PENDING_ACTION_TTL_MS / SECOND_MS,
      // Bind requestState to the user and connection so another connection cannot replay it.
      bind: () => `${principal.userId}\0${principal.connectionId}`,
    });
  }

  function createPendingEnvelope(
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

  async function waitForDecision(
    action: PendingActionRecord,
    signal: AbortSignal,
  ): Promise<PendingActionRecord> {
    const deadlineMs = Date.now() + waitMs;
    let current = action;
    while (
      !isSettledState(
        toPendingActionState(current, runtime.now()),
        runtime.now(),
      ) &&
      Date.now() < deadlineMs &&
      !signal.aborted
    ) {
      await sleepUntilAbort(pollMs, signal);
      current =
        (await runtime.pendingActions.getPendingAction(current.id)) ?? current;
    }
    return current;
  }

  async function createActionRecord(
    tool: AnyMcpTool<User>,
    args: Record<string, unknown>,
    argsKey: ArgsHash,
    principal: McpPrincipal,
  ): Promise<PendingActionRecord> {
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
      expiresAt: new Date(now.getTime() + PENDING_ACTION_TTL_MS),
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
    connectionId: ConnectionId,
    toolName: string,
    argsKey: ArgsHash,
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

  async function findActionForPrincipal(
    principal: McpPrincipal,
    actionId: string,
  ): Promise<PendingActionRecord> {
    const action = await runtime.pendingActions.getPendingAction(actionId);
    if (
      !action ||
      action.userId !== principal.userId ||
      action.connectionId !== principal.connectionId
    ) {
      throw new McpToolError(
        "not_found",
        "That pending action doesn't exist.",
        "Call the tool again.",
      );
    }
    return action;
  }

  async function findActionForUser(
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
    const state = toPendingActionState(action, runtime.now());
    const base = {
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
        outcome: state.outcome as PendingActionOutcome | null,
      };
    }
    return {
      ...base,
      status: state.status,
    };
  }
}

// Per MCP 2026-07-28, client capabilities travel on each request envelope.
function canClientOpenUrls(context: ServerContext): boolean {
  const envelope = context.mcpReq.envelope as
    | Record<string, unknown>
    | undefined;
  const capabilities = envelope?.[CLIENT_CAPABILITIES_META_KEY] as
    | ClientCapabilities
    | undefined;
  return capabilities?.elicitation?.url !== undefined;
}

function sleepUntilAbort(ms: number, signal: AbortSignal): Promise<void> {
  return new Promise<void>((resolve) => {
    const timer = setTimeout(resolve, ms);
    signal.addEventListener(
      "abort",
      () => {
        clearTimeout(timer);
        resolve();
      },
      { once: true },
    );
  });
}

function toPendingActionState(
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

type SettledActionState = Exclude<PendingActionState, { status: "pending" }>;

function isSettledState(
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

function createSettledEnvelope(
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
