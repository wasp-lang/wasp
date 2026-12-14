// The logic of the MCP pages, as hooks. The default components are views over
// them, and apps can build their own UI on the same hooks.
import * as React from "react";
import type { McpAppCall } from "../appEndpoints";
import type {
  AuthorizeRequestView,
  ConnectionView,
  PendingActionView,
  ScopeView,
} from "../views";

export type McpHooksOptions = {
  /** Calls the app's `/mcp-app` endpoints in the user's session. */
  call: McpAppCall;
};

export type Loadable<T> =
  | { status: "loading" }
  | { status: "ready"; data: T }
  | { status: "error"; message: string };

const errorMessage = (e: unknown) =>
  e instanceof Error ? e.message : "Something went wrong.";

// The pages act for the user, so they refuse to run inside a frame, where
// another site could trick the user into clicking (clickjacking). Wasp can't
// set `frame-ancestors` on the client's hosting, so the page checks itself.
const FRAMED_MESSAGE =
  "This page can't be opened inside another site. Open it in its own tab.";

function isFramed(): boolean {
  return window.top !== window.self;
}

// A page can come to the front under the user's cursor between the two clicks
// of a double click on another site (double-clickjacking). Like Chromium's
// permission prompts, approving only works once the page has been in front
// for a moment.
const MIN_SHOWN_MS = 500;

function useShownLongEnough(shown: boolean): () => boolean {
  const shownAt = React.useRef<number | null>(null);
  React.useEffect(() => {
    if (!shown) return;
    const restart = () => {
      shownAt.current = performance.now();
    };
    restart();
    // The page can be loaded in the background and brought to the front later.
    window.addEventListener("focus", restart);
    return () => window.removeEventListener("focus", restart);
  }, [shown]);
  return () =>
    shownAt.current !== null &&
    performance.now() - shownAt.current >= MIN_SHOWN_MS;
}

/**
 * Loads once on mount. `setData` replaces the data after a change. The signal
 * aborts when the component unmounts: the result is then dropped, and `load`
 * must check the signal before a side effect.
 * Every page loads through it, so none of them runs inside a frame.
 */
function useLoad<T>(load: (signal: AbortSignal) => Promise<T>) {
  const [state, setState] = React.useState<Loadable<T>>({ status: "loading" });
  React.useEffect(() => {
    if (isFramed()) {
      setState({ status: "error", message: FRAMED_MESSAGE });
      return;
    }
    const controller = new AbortController();
    const { signal } = controller;
    const setIfMounted = (loaded: Loadable<T>) => {
      if (!signal.aborted) setState(loaded);
    };
    load(signal)
      .then((data) => setIfMounted({ status: "ready", data }))
      .catch((e) =>
        setIfMounted({ status: "error", message: errorMessage(e) }),
      );
    return () => controller.abort();
    // Loads once: `load` only reads values fixed for the page's lifetime.
  }, []);
  const setData = (update: (data: T) => T) =>
    setState((s) =>
      s.status === "ready" ? { ...s, data: update(s.data) } : s,
    );
  return { state, setData };
}

export type McpConsent = {
  /** The authorization request the page was opened with, once checked. */
  request: Loadable<AuthorizeRequestView>;
  /** The scopes the user is allowing: what the agent asked for, plus what it already has. */
  selectedScopes: string[];
  setSelectedScopes: (scopes: string[]) => void;
  /** Whether the agent's destructive tool calls wait for the user's approval. */
  requireConfirmation: boolean;
  setRequireConfirmation: (requireConfirmation: boolean) => void;
  submitting: boolean;
  submitError: string | null;
  /**
   * Allows the agent the selected scopes and sends the browser back to it.
   * Ignored until the page has been in front for half a second.
   */
  approve: () => Promise<void>;
  /** Denies the agent and sends the browser back to it. */
  deny: () => Promise<void>;
};

export type McpConnectionsState = {
  /** The user's connections and the app's scopes. */
  connections: Loadable<{ connections: ConnectionView[]; scopes: ScopeView[] }>;
  /** Agents with a change in flight, by client ID. */
  busy: ReadonlySet<string>;
  changeError: string | null;
  /** Sets what the agent may do: at most the scopes it asked for. */
  updateScopes: (clientId: string, scopes: string[]) => Promise<void>;
  /** Turns approvals of the agent's destructive tool calls on or off. */
  updateRequireConfirmation: (
    clientId: string,
    requireConfirmation: boolean,
  ) => Promise<void>;
  /** Disconnects the agent. */
  revoke: (clientId: string) => Promise<void>;
};

export type McpConfirmActionState = {
  /** The destructive tool call the page was opened for. */
  action: Loadable<PendingActionView>;
  submitting: boolean;
  submitError: string | null;
  /**
   * Runs the tool once, right away. Ignored until the page has been in front
   * for half a second.
   */
  approve: () => Promise<void>;
  /** Refuses the call. Nothing runs. */
  deny: () => Promise<void>;
};

export function createMcpHooks({ call }: McpHooksOptions) {
  /**
   * The consent logic, for the page `app.mcp.consentRoute` points to. It reads
   * the authorization request from the page's query string. `McpConsentForm`
   * is built on it.
   */
  function useMcpConsent(): McpConsent {
    // The consent page is the OAuth authorization endpoint: the request is its query.
    const query = React.useMemo(() => window.location.search, []);
    const [selectedScopes, setSelectedScopes] = React.useState<string[]>([]);
    const [requireConfirmation, setRequireConfirmation] = React.useState(true);
    const [submitting, setSubmitting] = React.useState(false);
    const [submitError, setSubmitError] = React.useState<string | null>(null);

    const { state: request } = useLoad(async (signal) => {
      const described = await call("authorize/describe", { query });
      signal.throwIfAborted();
      // Problems the client should hear about go back to it. A bad client or
      // redirect URI throws instead, so it's shown here and never redirected.
      if (!described.ok) {
        window.location.assign(described.redirectTo);
        return new Promise<never>(() => {});
      }
      // What the agent asked for, plus what this user already granted it.
      const existing = described.existingConnection?.scopes ?? [];
      setSelectedScopes(
        described.scopes
          .map((s) => s.scope)
          .filter(
            (s) =>
              described.requestedScopes.includes(s) || existing.includes(s),
          ),
      );
      setRequireConfirmation(
        described.existingConnection?.requireConfirmation ?? true,
      );
      return described;
    });
    const shownLongEnough = useShownLongEnough(request.status === "ready");

    async function decide(decision: "approve" | "deny") {
      setSubmitting(true);
      setSubmitError(null);
      try {
        const { redirectTo } =
          decision === "approve"
            ? await call("authorize/approve", {
                query,
                scopes: selectedScopes,
                requireConfirmation,
              })
            : await call("authorize/deny", { query });
        window.location.assign(redirectTo);
      } catch (e) {
        setSubmitting(false);
        setSubmitError(errorMessage(e));
      }
    }

    return {
      request,
      selectedScopes,
      setSelectedScopes,
      requireConfirmation,
      setRequireConfirmation,
      submitting,
      submitError,
      approve: async () => {
        if (shownLongEnough()) await decide("approve");
      },
      deny: () => decide("deny"),
    };
  }

  /**
   * The user's connections, with ways to change what each agent may do or
   * disconnect it. `McpConnections` is built on it.
   */
  function useMcpConnections(): McpConnectionsState {
    const { state: connections, setData } = useLoad(() =>
      call("connections/list", {}),
    );
    // Agents with a change in flight; their controls are disabled meanwhile.
    const [busy, setBusy] = React.useState<ReadonlySet<string>>(new Set());
    const [changeError, setChangeError] = React.useState<string | null>(null);

    async function change(
      clientId: string,
      run: () => Promise<(connections: ConnectionView[]) => ConnectionView[]>,
    ) {
      setBusy((b) => new Set(b).add(clientId));
      setChangeError(null);
      try {
        const apply = await run();
        setData((d) => ({ ...d, connections: apply(d.connections) }));
      } catch (e) {
        setChangeError(errorMessage(e));
      } finally {
        setBusy((b) => {
          const next = new Set(b);
          next.delete(clientId);
          return next;
        });
      }
    }

    const update = (
      clientId: string,
      patch: { scopes?: string[]; requireConfirmation?: boolean },
    ) =>
      change(clientId, async () => {
        const updated = await call("connections/update", {
          clientId,
          ...patch,
        });
        return (cs) => cs.map((c) => (c.clientId === clientId ? updated : c));
      });

    const revoke = (clientId: string) =>
      change(clientId, async () => {
        await call("connections/revoke", { clientId });
        return (cs) => cs.filter((c) => c.clientId !== clientId);
      });

    return {
      connections,
      busy,
      changeError,
      updateScopes: (clientId, scopes) => update(clientId, { scopes }),
      updateRequireConfirmation: (clientId, requireConfirmation) =>
        update(clientId, { requireConfirmation }),
      revoke,
    };
  }

  /**
   * The approval logic, for the page `app.mcp.confirmRoute` points to. It
   * reads the action from the URL. `McpConfirmAction` is built on it.
   */
  function useMcpConfirmAction(): McpConfirmActionState {
    const actionId = React.useMemo(
      () => new URLSearchParams(window.location.search).get("action") ?? "",
      [],
    );
    const { state: action, setData } = useLoad(() =>
      call("actions/get", { actionId }),
    );
    const shownLongEnough = useShownLongEnough(action.status === "ready");
    const [submitting, setSubmitting] = React.useState(false);
    const [submitError, setSubmitError] = React.useState<string | null>(null);

    async function decide(decision: "approve" | "deny") {
      setSubmitting(true);
      setSubmitError(null);
      try {
        const decided = await call(
          decision === "approve" ? "actions/approve" : "actions/deny",
          { actionId },
        );
        setData(() => decided);
      } catch (e) {
        setSubmitError(errorMessage(e));
      } finally {
        setSubmitting(false);
      }
    }

    return {
      action,
      submitting,
      submitError,
      approve: async () => {
        if (shownLongEnough()) await decide("approve");
      },
      deny: () => decide("deny"),
    };
  }

  return { useMcpConsent, useMcpConnections, useMcpConfirmAction };
}

export type McpHooks = ReturnType<typeof createMcpHooks>;
