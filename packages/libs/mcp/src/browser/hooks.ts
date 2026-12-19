import {
  useMutation,
  useQuery,
  useQueryClient,
  type UseQueryResult,
} from "@tanstack/react-query";
import * as React from "react";
import type { McpAppCall, McpAppEndpoints } from "../appEndpoints";
import type { AuthorizeRequest } from "../authorize";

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

    const isApproveReady = useShownLongEnough(request.isSuccess);

    const decisionMutation = useMutation<
      McpAppEndpoints["authorize/approve"]["result"],
      Error,
      Decision
    >({
      mutationFn: (decision) =>
        decision === "approve"
          ? guardedCallEndpoint("authorize/approve", {
              query: authorizeQueryString,
              scopes: selectedScopes,
            })
          : guardedCallEndpoint("authorize/deny", {
              query: authorizeQueryString,
            }),
      onSuccess: ({ redirectTo }) => {
        redirectToExternalUrl(redirectTo);
      },
    });

    const submission: SubmissionState = decisionMutation.isLoading
      ? { status: "submitting" }
      : decisionMutation.error
        ? { status: "error", error: decisionMutation.error }
        : { status: "idle" };

    return {
      request,
      selectedScopes,
      setSelectedScopes: setEditedScopes,
      isApproveReady,
      submission,
      approve: () => {
        if (isApproveReady) {
          decisionMutation.mutate("approve");
        }
      },
      deny: () => decisionMutation.mutate("deny"),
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
      revoke: (clientId) =>
        runClientAction(clientId, () => revokeMutation.mutateAsync(clientId)),
    };
  }

  return { useMcpConsent, useMcpConnections };
}

export type McpHooks = ReturnType<typeof createMcpHooks>;

export type McpHooksOptions = {
  callEndpoint: McpAppCall;
};

export type McpConsentState = {
  request: UseQueryResult<AuthorizeRequest, Error>;
  selectedScopes: string[];
  setSelectedScopes: (scopes: string[]) => void;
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
  revoke: (clientId: string) => Promise<void>;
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
