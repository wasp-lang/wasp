import {
  CLIENT_CAPABILITIES_META_KEY,
  createRequestStateCodec,
  inputRequired,
  inputResponse,
  type ClientCapabilities,
  type InputRequiredResult,
  type ServerContext,
} from "@modelcontextprotocol/server";
import type { AnyMcpTool, McpPrincipal } from "../config";
import { McpToolError } from "../errors";
import type { McpRuntime } from "../runtime";
import type { PendingActionRecord } from "../store";
import { SECOND_MS } from "../time";
import { PENDING_ACTION_TTL_MS } from "./index";
import {
  createPendingEnvelope,
  createSettledEnvelope,
  getPendingActionState,
  isSettledState,
  type ConfirmationEnvelope,
  type ConfirmationError,
} from "./state";

const DEFAULT_WAIT_MS = 20 * SECOND_MS;
const DEFAULT_POLL_MS = 1 * SECOND_MS;
const DEFAULT_MAX_WAITS = 8;

type ConfirmationRequestState = {
  actionId: string;
  tool: string;
  waits: number;
};

export function createRequestStateVerifier<User>(
  runtime: McpRuntime<User>,
  principal: McpPrincipal,
) {
  return createStateCodec(runtime, principal).verify;
}

// Per MCP 2026-07-28, client capabilities travel on each request envelope.
export function canClientOpenUrls(context: ServerContext): boolean {
  const envelope = context.mcpReq.envelope as
    | Record<string, unknown>
    | undefined;
  const capabilities = envelope?.[CLIENT_CAPABILITIES_META_KEY] as
    | ClientCapabilities
    | undefined;
  return capabilities?.elicitation?.url !== undefined;
}

export async function createElicitationRequest<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  action: PendingActionRecord,
  principal: McpPrincipal,
  context: ServerContext,
): Promise<InputRequiredResult> {
  return inputRequired({
    inputRequests: {
      confirm: inputRequired.elicitUrl({
        url: runtime.urls.confirmUrl(action.id),
        message: `Approve ${tool.title ?? tool.name} in ${runtime.appLabel}`,
      }),
    },
    requestState: await createStateCodec(runtime, principal).mint(
      { actionId: action.id, tool: tool.name, waits: 0 },
      context,
    ),
  });
}

export async function resumeConfirmation<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  principal: McpPrincipal,
  context: ServerContext,
): Promise<
  ConfirmationEnvelope | ConfirmationError | InputRequiredResult | undefined
> {
  const state = context.mcpReq.requestState<ConfirmationRequestState>();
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

  let action = await findActionForPrincipal(runtime, principal, state.actionId);
  const answer = inputResponse(context.mcpReq.inputResponses, "confirm");
  const isPending =
    getPendingActionState(action, runtime.now()).status === "pending";

  if (isPending && hasDeclined(answer)) {
    // Withdraw the request when the user declines to open the page so the link cannot be used later.
    await runtime.pendingActions.decidePendingAction(
      action.id,
      "denied",
      runtime.now(),
    );
    action =
      (await runtime.pendingActions.getPendingAction(action.id)) ?? action;
  } else if (isPending && hasCancelled(answer)) {
    return createPendingEnvelope(
      runtime,
      action,
      "The user dismissed the prompt, so nothing has happened yet. Share confirmUrl with the user, this runs once they approve it.",
    );
  }

  action = await waitForDecision(runtime, action, context.mcpReq.signal);
  const now = runtime.now();
  const actionState = getPendingActionState(action, now);
  if (isSettledState(actionState, now)) {
    await runtime.pendingActions.markPendingActionReported(action.id, now);
    return createSettledEnvelope(action.id, actionState);
  }

  const maxWaits = runtime.confirmationPolling?.maxWaits ?? DEFAULT_MAX_WAITS;
  if (state.waits + 1 >= maxWaits) {
    return createPendingEnvelope(
      runtime,
      action,
      "The user hasn't decided yet, so nothing has happened. Share confirmUrl with the user, this runs once they approve it.",
    );
  }

  // State-only retry lets the client continue waiting without re-prompting the user.
  return inputRequired({
    requestState: await createStateCodec(runtime, principal).mint(
      { ...state, waits: state.waits + 1 },
      context,
    ),
  });
}

function createStateCodec<User>(
  runtime: McpRuntime<User>,
  principal: McpPrincipal,
) {
  return createRequestStateCodec<ConfirmationRequestState>({
    key: runtime.requestStateKey,
    ttlSeconds: PENDING_ACTION_TTL_MS / SECOND_MS,
    // Bind requestState to the user and connection so another connection cannot replay it.
    bind: () => `${principal.userId}\0${principal.connectionId}`,
  });
}

function hasDeclined(answer: ReturnType<typeof inputResponse>): boolean {
  return answer.kind === "elicit" && answer.action === "decline";
}

function hasCancelled(answer: ReturnType<typeof inputResponse>): boolean {
  return answer.kind === "elicit" && answer.action === "cancel";
}

async function waitForDecision<User>(
  runtime: McpRuntime<User>,
  action: PendingActionRecord,
  signal: AbortSignal,
): Promise<PendingActionRecord> {
  const waitMs = runtime.confirmationPolling?.waitMs ?? DEFAULT_WAIT_MS;
  const pollMs = runtime.confirmationPolling?.pollMs ?? DEFAULT_POLL_MS;
  const deadlineMs = Date.now() + waitMs;
  let current = action;

  while (shouldKeepWaiting(runtime, current, deadlineMs, signal)) {
    await sleepUntilAbort(pollMs, signal);
    current =
      (await runtime.pendingActions.getPendingAction(current.id)) ?? current;
  }
  return current;
}

function shouldKeepWaiting<User>(
  runtime: McpRuntime<User>,
  action: PendingActionRecord,
  deadlineMs: number,
  signal: AbortSignal,
): boolean {
  const now = runtime.now();
  return (
    !isSettledState(getPendingActionState(action, now), now) &&
    Date.now() < deadlineMs &&
    !signal.aborted
  );
}

async function findActionForPrincipal<User>(
  runtime: McpRuntime<User>,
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

function sleepUntilAbort(ms: number, signal: AbortSignal): Promise<void> {
  return new Promise<void>((resolve) => {
    const onAbort = () => {
      clearTimeout(timer);
      resolve();
    };
    const timer = setTimeout(() => {
      signal.removeEventListener("abort", onAbort);
      resolve();
    }, ms);
    signal.addEventListener("abort", onAbort, { once: true });
  });
}
