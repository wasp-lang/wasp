import {
  useMutation,
  useQuery,
  useQueryClient,
  type UseQueryResult,
} from "@tanstack/react-query";
import * as React from "react";
import type { McpAppCall } from "../appEndpoints";
import type {
  AuthorizeRequest,
  ConnectionSummary,
  PendingActionSummary,
  ScopeOption,
} from "../types";

export type McpHooksOptions = {
  callEndpoint: McpAppCall;
};

export type SubmissionState =
  | { status: "idle" }
  | { status: "submitting" }
  | { status: "error"; error: Error };

export type McpConsent = {
  request: UseQueryResult<AuthorizeRequest, Error>;
  selectedScopes: string[];
  setSelectedScopes: (scopes: string[]) => void;
  requireConfirmation: boolean;
  setRequireConfirmation: (requireConfirmation: boolean) => void;
  submission: SubmissionState;
  approve: () => Promise<void>;
  deny: () => Promise<void>;
};

export type McpConnectionsData = {
  connections: ConnectionSummary[];
  scopes: ScopeOption[];
};

export type McpConnectionsState = {
  connections: UseQueryResult<McpConnectionsData, Error>;
  busyClientIds: ReadonlySet<string>;
  changeError: Error | null;
  updateScopes: (clientId: string, scopes: string[]) => Promise<void>;
  updateRequireConfirmation: (
    clientId: string,
    requireConfirmation: boolean,
  ) => Promise<void>;
  revoke: (clientId: string) => Promise<void>;
};

export type McpConfirmActionState = {
  action: UseQueryResult<PendingActionSummary, Error>;
  submission: SubmissionState;
  approve: () => Promise<void>;
  deny: () => Promise<void>;
};

export function createMcpHooks({ callEndpoint }: McpHooksOptions) {
  function useMcpConsent(): McpConsent {
    const query = React.useMemo(() => window.location.search, []);
    const [selectedScopes, setSelectedScopes] = React.useState<string[]>([]);
    const [requireConfirmation, setRequireConfirmation] = React.useState(true);

    const request = useQuery<AuthorizeRequest, Error>({
      queryKey: ["wasp-mcp", "authorize", "describe", query],
      retry: false,
      refetchOnWindowFocus: false,
      queryFn: async () => {
        if (isInIframe()) {
          throw new Error(IFRAME_ERROR_MESSAGE);
        }
        const described = await callEndpoint("authorize/describe", { query });
        if (!described.ok) {
          window.location.assign(described.redirectTo);
          return new Promise<never>(() => {});
        }
        return described;
      },
      onSuccess: (described) => {
        const existingScopes = described.existingConnection?.scopes ?? [];
        setSelectedScopes(
          described.scopes
            .map((option) => option.scope)
            .filter(
              (scope) =>
                described.requestedScopes.includes(scope) ||
                existingScopes.includes(scope),
            ),
        );
        setRequireConfirmation(
          described.existingConnection?.requireConfirmation ?? true,
        );
      },
    });

    const isShownLongEnough = useShownLongEnough(request.isSuccess);

    const decisionMutation = useMutation<
      { redirectTo: string },
      Error,
      "approve" | "deny"
    >({
      mutationFn: async (decision) => {
        if (isInIframe()) {
          throw new Error(IFRAME_ERROR_MESSAGE);
        }
        return decision === "approve"
          ? callEndpoint("authorize/approve", {
              query,
              scopes: selectedScopes,
              requireConfirmation,
            })
          : callEndpoint("authorize/deny", { query });
      },
      onSuccess: ({ redirectTo }) => {
        window.location.assign(redirectTo);
      },
    });

    async function decide(decision: "approve" | "deny") {
      try {
        await decisionMutation.mutateAsync(decision);
      } catch {
        // Error state is captured in decisionMutation.error.
      }
    }

    const submission: SubmissionState = decisionMutation.isLoading
      ? { status: "submitting" }
      : decisionMutation.error
        ? { status: "error", error: decisionMutation.error }
        : { status: "idle" };

    return {
      request,
      selectedScopes,
      setSelectedScopes,
      requireConfirmation,
      setRequireConfirmation,
      submission,
      approve: async () => {
        if (isShownLongEnough()) {
          await decide("approve");
        }
      },
      deny: () => decide("deny"),
    };
  }

  function useMcpConnections(): McpConnectionsState {
    const queryClient = useQueryClient();
    const queryKey = ["wasp-mcp", "connections", "list"] as const;
    const [busyClientIds, setBusyClientIds] = React.useState<
      ReadonlySet<string>
    >(new Set());
    const [changeError, setChangeError] = React.useState<Error | null>(null);

    const connections = useQuery<McpConnectionsData, Error>({
      queryKey,
      retry: false,
      refetchOnWindowFocus: false,
      queryFn: async () => {
        if (isInIframe()) {
          throw new Error(IFRAME_ERROR_MESSAGE);
        }
        return callEndpoint("connections/list", {});
      },
    });

    const updateMutation = useMutation({
      mutationFn: (input: {
        clientId: string;
        scopes?: string[];
        requireConfirmation?: boolean;
      }) => callEndpoint("connections/update", input),
      onSuccess: (updated, { clientId }) => {
        queryClient.setQueryData<McpConnectionsData>(queryKey, (previous) =>
          previous
            ? {
                ...previous,
                connections: previous.connections.map((connection) =>
                  connection.clientId === clientId ? updated : connection,
                ),
              }
            : previous,
        );
      },
    });

    const revokeMutation = useMutation({
      mutationFn: (clientId: string) =>
        callEndpoint("connections/revoke", { clientId }),
      onSuccess: (_result, clientId) => {
        queryClient.setQueryData<McpConnectionsData>(queryKey, (previous) =>
          previous
            ? {
                ...previous,
                connections: previous.connections.filter(
                  (connection) => connection.clientId !== clientId,
                ),
              }
            : previous,
        );
      },
    });

    async function runClientAction(
      clientId: string,
      action: () => Promise<unknown>,
    ) {
      setBusyClientIds((previous) => new Set(previous).add(clientId));
      setChangeError(null);
      try {
        await action();
      } catch (e) {
        setChangeError(
          e instanceof Error ? e : new Error("Something went wrong."),
        );
      } finally {
        setBusyClientIds((previous) => {
          const next = new Set(previous);
          next.delete(clientId);
          return next;
        });
      }
    }

    return {
      connections,
      busyClientIds,
      changeError,
      updateScopes: (clientId, scopes) =>
        runClientAction(clientId, () =>
          updateMutation.mutateAsync({ clientId, scopes }),
        ),
      updateRequireConfirmation: (clientId, requireConfirmation) =>
        runClientAction(clientId, () =>
          updateMutation.mutateAsync({ clientId, requireConfirmation }),
        ),
      revoke: (clientId) =>
        runClientAction(clientId, () => revokeMutation.mutateAsync(clientId)),
    };
  }

  function useMcpConfirmAction(): McpConfirmActionState {
    const queryClient = useQueryClient();
    const actionId = React.useMemo(
      () => new URLSearchParams(window.location.search).get("action"),
      [],
    );
    const queryKey = ["wasp-mcp", "actions", "get", actionId] as const;

    const action = useQuery<PendingActionSummary, Error>({
      queryKey,
      retry: false,
      refetchOnWindowFocus: false,
      queryFn: async () => {
        if (isInIframe()) {
          throw new Error(IFRAME_ERROR_MESSAGE);
        }
        if (!actionId) {
          throw new Error("This approval link is missing an action ID.");
        }
        return callEndpoint("actions/get", { actionId });
      },
    });

    const isShownLongEnough = useShownLongEnough(action.isSuccess);

    const decisionMutation = useMutation<
      PendingActionSummary,
      Error,
      "approve" | "deny"
    >({
      mutationFn: async (decision) => {
        if (isInIframe()) {
          throw new Error(IFRAME_ERROR_MESSAGE);
        }
        if (!actionId) {
          throw new Error("This approval link is missing an action ID.");
        }
        return callEndpoint(
          decision === "approve" ? "actions/approve" : "actions/deny",
          { actionId },
        );
      },
      onSuccess: (decided) => {
        queryClient.setQueryData<PendingActionSummary>(queryKey, decided);
      },
    });

    async function decide(decision: "approve" | "deny") {
      try {
        await decisionMutation.mutateAsync(decision);
      } catch {
        // Error state is captured in decisionMutation.error.
      }
    }

    const submission: SubmissionState = decisionMutation.isLoading
      ? { status: "submitting" }
      : decisionMutation.error
        ? { status: "error", error: decisionMutation.error }
        : { status: "idle" };

    return {
      action,
      submission,
      approve: async () => {
        if (isShownLongEnough()) {
          await decide("approve");
        }
      },
      deny: () => decide("deny"),
    };
  }

  return { useMcpConsent, useMcpConnections, useMcpConfirmAction };
}

export type McpHooks = ReturnType<typeof createMcpHooks>;

// Refuse to run inside an iframe to prevent clickjacking because Wasp cannot control client host headers.
const IFRAME_ERROR_MESSAGE =
  "This page can't be opened inside another site. Open it in its own tab.";

function isInIframe(): boolean {
  return window.top !== window.self;
}

// Require the page to stay visible briefly before approving to mitigate double-clickjacking.
function useShownLongEnough(isShown: boolean): () => boolean {
  const minShownMs = 500;
  const shownAtRef = React.useRef<number | null>(null);

  React.useEffect(() => {
    if (!isShown) {
      return;
    }
    const resetTimer = () => {
      shownAtRef.current = performance.now();
    };
    resetTimer();
    window.addEventListener("focus", resetTimer);
    return () => window.removeEventListener("focus", resetTimer);
  }, [isShown]);

  return () =>
    shownAtRef.current !== null &&
    performance.now() - shownAtRef.current >= minShownMs;
}
