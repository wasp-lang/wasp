import { clsx, FormMessageError } from "@wasp/lib-sdk-core/browser";
import type { PendingActionSummary } from "../../pendingActions";
import type { McpHooks, SubmissionState } from "../hooks";
import styles from "../McpComponents.module.css";
import {
  ClientPanel,
  DecisionButtons,
  Shell,
  type McpCustomizationOptions,
} from "./shared";

export function createMcpConfirmAction(
  useMcpConfirmAction: McpHooks["useMcpConfirmAction"],
) {
  return function McpConfirmAction({
    logo,
    appearance,
  }: McpCustomizationOptions) {
    const confirmAction = useMcpConfirmAction();

    return (
      <Shell
        className="wasp-mcp-confirm"
        logo={logo}
        appearance={appearance}
        query={confirmAction.action}
        loadingText="Loading the request…"
        errorTitle="Can't show this request"
      >
        {(action) => (
          <ConfirmActionBody
            action={action}
            isApproveReady={confirmAction.isApproveReady}
            submission={confirmAction.submission}
            onApprove={confirmAction.approve}
            onDeny={confirmAction.deny}
          />
        )}
      </Shell>
    );
  };
}

function ConfirmActionBody({
  action,
  isApproveReady,
  submission,
  onApprove,
  onDeny,
}: {
  action: PendingActionSummary;
  isApproveReady: boolean;
  submission: SubmissionState;
  onApprove: () => void;
  onDeny: () => void;
}) {
  const summary = (
    <div className={clsx("wasp-mcp-confirm-summary", styles.panel)}>
      <strong>{action.summary.title}</strong>
      {action.summary.details && (
        <span className={styles.muted}>{action.summary.details}</span>
      )}
    </div>
  );

  if (action.status === "pending") {
    return (
      <>
        <h2 className={styles.title}>Approve this action?</h2>
        <p className={styles.text}>
          An agent connected to your account wants to do something that can't be
          undone:
        </p>
        {summary}
        <p className={styles.muted}>Requested by:</p>
        <ClientPanel
          className="wasp-mcp-confirm-client"
          name={action.clientName}
          host={action.clientHost}
        />
        <p className={styles.muted}>
          Nothing happens unless you approve. This request expires at{" "}
          {formatTime(action.expiresAt)}.
        </p>
        {submission.status === "error" && (
          <FormMessageError role="alert">
            {submission.error.message}
          </FormMessageError>
        )}
        <DecisionButtons
          classPrefix="wasp-mcp-confirm"
          approveLabel="Approve"
          disabled={submission.status === "submitting"}
          isApproveDisabled={!isApproveReady}
          onApprove={onApprove}
          onDeny={onDeny}
        />
      </>
    );
  }

  const outcome = formatOutcomeMessage(action);
  return (
    <>
      <h2 className={styles.title}>{outcome.title}</h2>
      {summary}
      {outcome.isError ? (
        <FormMessageError role="alert">{outcome.text}</FormMessageError>
      ) : (
        <p className={styles.text}>{outcome.text}</p>
      )}
    </>
  );
}

type OutcomeMessage = {
  title: string;
  text: string;
  isError: boolean;
};

function formatOutcomeMessage(
  action: Exclude<PendingActionSummary, { status: "pending" }>,
): OutcomeMessage {
  switch (action.status) {
    case "approved":
      if (action.outcome === null) {
        return {
          title: "Approved",
          text: "Running or outcome unavailable. Check your app to confirm what happened.",
          isError: false,
        };
      }
      return action.outcome.ok
        ? {
            title: "Approved",
            text: "Done. The agent will see the result.",
            isError: false,
          }
        : {
            title: "Approved, but it failed",
            text: action.outcome.error.message,
            isError: true,
          };
    case "denied":
      return {
        title: "Denied",
        text: "Nothing was done. The agent will be told.",
        isError: false,
      };
    case "expired":
      return {
        title: "Expired",
        text: "This request expired, so nothing was done.",
        isError: false,
      };
  }
}

function formatTime(isoDate: string): string {
  return new Date(isoDate).toLocaleTimeString();
}
