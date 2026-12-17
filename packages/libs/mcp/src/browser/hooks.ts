import { useMutation, useQuery } from "@tanstack/react-query";
import * as React from "react";
import type { McpAppCall } from "../appEndpoints";
import type { AuthorizeRequest } from "../types";

export type McpHooksOptions = {
  callEndpoint: McpAppCall;
};

export type Loadable<Data> =
  | { status: "loading" }
  | { status: "ready"; data: Data }
  | { status: "error"; message: string };

export type McpConsent = {
  request: Loadable<AuthorizeRequest>;
  selectedScopes: string[];
  setSelectedScopes: (scopes: string[]) => void;
  isSubmitting: boolean;
  submitError: string | null;
  approve: () => Promise<void>;
  deny: () => Promise<void>;
};

export function createMcpHooks({ callEndpoint }: McpHooksOptions) {
  function useMcpConsent(): McpConsent {
    const query = React.useMemo(() => window.location.search, []);
    const [selectedScopes, setSelectedScopes] = React.useState<string[]>([]);
    const [submitError, setSubmitError] = React.useState<string | null>(null);

    const requestQuery = useQuery({
      queryKey: ["wasp-mcp", "authorize", "describe", query],
      retry: false,
      refetchOnWindowFocus: false,
      queryFn: async (): Promise<AuthorizeRequest> => {
        if (isInIframe()) {
          throw new Error(IFRAME_ERROR_MESSAGE);
        }
        const described = await callEndpoint("authorize/describe", { query });
        if (!described.ok) {
          window.location.assign(described.redirectTo);
          return new Promise<never>(() => {});
        }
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
        return described;
      },
    });

    const request: Loadable<AuthorizeRequest> = requestQuery.isLoading
      ? { status: "loading" }
      : requestQuery.isError
        ? { status: "error", message: getErrorMessage(requestQuery.error) }
        : { status: "ready", data: requestQuery.data };

    const isShownLongEnough = useShownLongEnough(request.status === "ready");

    const decisionMutation = useMutation({
      mutationFn: async (decision: "approve" | "deny") => {
        if (isInIframe()) {
          throw new Error(IFRAME_ERROR_MESSAGE);
        }
        return decision === "approve"
          ? callEndpoint("authorize/approve", { query, scopes: selectedScopes })
          : callEndpoint("authorize/deny", { query });
      },
      onMutate: () => {
        setSubmitError(null);
      },
      onSuccess: ({ redirectTo }) => {
        window.location.assign(redirectTo);
      },
      onError: (error) => {
        setSubmitError(getErrorMessage(error));
      },
    });

    async function decide(decision: "approve" | "deny") {
      try {
        await decisionMutation.mutateAsync(decision);
      } catch {
        // Error state is captured in onError.
      }
    }

    return {
      request,
      selectedScopes,
      setSelectedScopes,
      isSubmitting: decisionMutation.isLoading,
      submitError,
      approve: async () => {
        if (isShownLongEnough()) {
          await decide("approve");
        }
      },
      deny: () => decide("deny"),
    };
  }

  return { useMcpConsent };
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

function getErrorMessage(error: unknown): string {
  return error instanceof Error ? error.message : "Something went wrong.";
}
