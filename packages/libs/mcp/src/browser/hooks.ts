import {
  useMutation,
  useQuery,
  type UseQueryResult,
} from "@tanstack/react-query";
import * as React from "react";
import type { McpAppCall } from "../appEndpoints";
import type { AuthorizeRequest } from "../types";

export type McpHooksOptions = {
  callEndpoint: McpAppCall;
};

export type SubmissionState =
  | { status: "idle" }
  | { status: "submitting" }
  | { status: "error"; error: Error };

export type McpConsent = {
  request: UseQueryResult<AuthorizeRequest, Error>;
  submission: SubmissionState;
  approve: () => Promise<void>;
  deny: () => Promise<void>;
};

export function createMcpHooks({ callEndpoint }: McpHooksOptions) {
  function useMcpConsent(): McpConsent {
    const query = React.useMemo(() => window.location.search, []);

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
          ? callEndpoint("authorize/approve", { query })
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
      submission,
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
