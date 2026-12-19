import {
  useMutation,
  useQuery,
  useQueryClient,
  type UseQueryResult,
} from "@tanstack/react-query";
import * as React from "react";
import type { McpAppCall, McpAppEndpoints } from "../appEndpoints";
import type { AuthorizeRequest } from "../authorize";
import type { PendingActionSummary } from "../pendingActions";

export function createMcpHooks({ callEndpoint }: McpHooksOptions) {
  const guardedCallEndpoint: McpAppCall = async (endpoint, body) => {
    assertNotInIframe();
    return callEndpoint(endpoint, body);
  };

  function useMcpConsent(): McpConsentState {
    const authorizeQueryString = React.useMemo(
      () => window.location.search,
      [],
    );
    const [editedScopes, setEditedScopes] = React.useState<string[] | null>(
      null,
    );
    const [editedRequireConfirmation, setEditedRequireConfirmation] =
      React.useState<boolean | null>(null);

    const request = useQuery<AuthorizeRequest, Error>({
      ...MCP_QUERY_OPTIONS,
      queryKey: ["wasp-mcp", "authorize", "describe", authorizeQueryString],
      queryFn: async () => {
        const described = await guardedCallEndpoint("authorize/describe", {
          query: authorizeQueryString,
        });
        if (!described.ok) {
          redirectToExternalUrl(described.redirectTo);
          return new Promise<never>(() => {});
        }
        return described;
      },
    });

    const selectedScopes = React.useMemo(
      () =>
        editedScopes ??
        (request.data ? getInitialSelectedScopes(request.data) : []),
      [editedScopes, request.data],
    );
    const requireConfirmation =
      editedRequireConfirmation ??
      request.data?.existingConnection?.requireConfirmation ??
      true;

    const decision = useDecision({
      isShown: request.isSuccess,
      onDecide: (choice) =>
        choice === "approve"
          ? guardedCallEndpoint("authorize/approve", {
              query: authorizeQueryString,
              scopes: selectedScopes,
              requireConfirmation,
            })
          : guardedCallEndpoint("authorize/deny", {
              query: authorizeQueryString,
            }),
      onSuccess: ({ redirectTo }) => {
        redirectToExternalUrl(redirectTo);
      },
    });

    return {
      request,
      selectedScopes,
      setSelectedScopes: setEditedScopes,
      requireConfirmation,
      setRequireConfirmation: setEditedRequireConfirmation,
      ...decision,
    };
  }

  function useMcpConnections(): McpConnectionsState {
    const queryClient = useQueryClient();
    const queryKey = ["wasp-mcp", "connections", "list"] as const;
    const [busyClientIds, setBusyClientIds] = React.useState<
      ReadonlySet<string>
    >(new Set());

    const connections = useQuery<McpConnectionsData, Error>({
      ...MCP_QUERY_OPTIONS,
      queryKey,
      queryFn: () => guardedCallEndpoint("connections/list", {}),
    });

    const updateMutation = useMutation<
      McpAppEndpoints["connections/update"]["result"],
      Error,
      McpAppEndpoints["connections/update"]["body"]
    >({
      mutationFn: (body) => guardedCallEndpoint("connections/update", body),
      onSuccess: () => {
        queryClient.invalidateQueries({ queryKey });
      },
    });

    const revokeMutation = useMutation<
      McpAppEndpoints["connections/revoke"]["result"],
      Error,
      string
    >({
      mutationFn: (clientId) =>
        guardedCallEndpoint("connections/revoke", { clientId }),
      onSuccess: () => {
        queryClient.invalidateQueries({ queryKey });
      },
    });

    async function runClientAction(
      clientId: string,
      action: () => Promise<unknown>,
    ) {
      setBusyClientIds((previous) => new Set(previous).add(clientId));
      try {
        await action();
      } catch {
        // Error state is exposed via updateMutation.error / revokeMutation.error.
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
      changeError: updateMutation.error ?? revokeMutation.error ?? null,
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
      ...MCP_QUERY_OPTIONS,
      queryKey,
      queryFn: () =>
        guardedCallEndpoint("actions/get", {
          actionId: requireActionId(actionId),
        }),
    });

    const decision = useDecision({
      isShown: action.isSuccess,
      onDecide: (choice) =>
        guardedCallEndpoint(
          choice === "approve" ? "actions/approve" : "actions/deny",
          { actionId: requireActionId(actionId) },
        ),
      onSuccess: (decided) => {
        queryClient.setQueryData<PendingActionSummary>(queryKey, decided);
      },
    });

    return {
      action,
      ...decision,
    };
  }

  return { useMcpConsent, useMcpConnections, useMcpConfirmAction };
}

export type McpHooks = ReturnType<typeof createMcpHooks>;

export type McpHooksOptions = {
  callEndpoint: McpAppCall;
};

export type McpConsentState = {
  request: UseQueryResult<AuthorizeRequest, Error>;
  selectedScopes: string[];
  setSelectedScopes: (scopes: string[]) => void;
  requireConfirmation: boolean;
  setRequireConfirmation: (requireConfirmation: boolean) => void;
  isApproveReady: boolean;
  submission: SubmissionState;
  approve: () => void;
  deny: () => void;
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
  isApproveReady: boolean;
  submission: SubmissionState;
  approve: () => void;
  deny: () => void;
};

export type McpConnectionsData = McpAppEndpoints["connections/list"]["result"];

export type SubmissionState =
  | { status: "idle" }
  | { status: "submitting" }
  | { status: "error"; error: Error };

type Decision = "approve" | "deny";

const MCP_QUERY_OPTIONS = {
  retry: false,
  refetchOnWindowFocus: false,
} as const;

const IFRAME_ERROR_MESSAGE =
  "This page can't be opened inside another site. Open it in its own tab.";

function useDecision<TResult>({
  isShown,
  onDecide,
  onSuccess,
}: {
  isShown: boolean;
  onDecide: (decision: Decision) => Promise<TResult>;
  onSuccess: (result: TResult) => void;
}) {
  const isApproveReady = useShownLongEnough(isShown);
  const mutation = useMutation<TResult, Error, Decision>({
    mutationFn: onDecide,
    onSuccess,
  });

  const submission: SubmissionState = mutation.isLoading
    ? { status: "submitting" }
    : mutation.error
      ? { status: "error", error: mutation.error }
      : { status: "idle" };

  return {
    isApproveReady,
    submission,
    approve: () => {
      if (isApproveReady) {
        mutation.mutate("approve");
      }
    },
    deny: () => mutation.mutate("deny"),
  };
}

function requireActionId(actionId: string | null): string {
  if (!actionId) {
    throw new Error("This approval link is missing an action ID.");
  }
  return actionId;
}

function getInitialSelectedScopes(described: AuthorizeRequest): string[] {
  const existingScopes = described.existingConnection?.scopes ?? [];
  return described.scopes
    .map((option) => option.scope)
    .filter(
      (scope) =>
        described.requestedScopes.includes(scope) ||
        existingScopes.includes(scope),
    );
}

function redirectToExternalUrl(url: string): void {
  window.location.assign(url);
}

// Refuse to run inside an iframe to prevent clickjacking because Wasp does not control client host frame-ancestors / X-Frame-Options headers.
function assertNotInIframe(): void {
  if (window.top !== window.self) {
    throw new Error(IFRAME_ERROR_MESSAGE);
  }
}

// Require the page to stay visible briefly before approving to mitigate double-clickjacking.
function useShownLongEnough(isShown: boolean): boolean {
  const minShownMs = 500;
  const [isReady, setIsReady] = React.useState(false);

  React.useEffect(() => {
    if (!isShown) {
      setIsReady(false);
      return;
    }

    let timer: ReturnType<typeof setTimeout> | undefined;
    const armGuard = () => {
      setIsReady(false);
      if (timer !== undefined) {
        clearTimeout(timer);
      }
      timer = setTimeout(() => setIsReady(true), minShownMs);
    };

    armGuard();
    window.addEventListener("focus", armGuard);
    return () => {
      window.removeEventListener("focus", armGuard);
      if (timer !== undefined) {
        clearTimeout(timer);
      }
    };
  }, [isShown]);

  return isReady;
}
