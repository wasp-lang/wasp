import { FormMessageError } from "@wasp/lib-sdk-core/browser";
import type { McpHooks } from "../hooks";
import styles from "../McpComponents.module.css";
import type { CreateMcpComponentsOptions } from "./index";
import {
  ClientPanel,
  ConfirmationToggle,
  DecisionButtons,
  ScopeChecklist,
  Shell,
  type McpCustomizationOptions,
} from "./shared";

export function createMcpConsentForm(
  useMcpConsent: McpHooks["useMcpConsent"],
  options: CreateMcpComponentsOptions,
) {
  return function McpConsentForm({
    appName,
    logo,
    appearance,
  }: { appName?: string } & McpCustomizationOptions) {
    const consent = useMcpConsent();
    const resolvedAppName = appName ?? options.defaultAppName ?? "your account";
    const isSubmitting = consent.submission.status === "submitting";

    return (
      <Shell
        className="wasp-mcp-consent"
        logo={logo}
        appearance={appearance}
        query={consent.request}
        loadingText="Checking the request…"
        errorTitle="This agent can't connect"
      >
        {(request) => (
          <>
            <h2 className={styles.title}>Connect {request.clientName}?</h2>
            <ClientPanel
              className="wasp-mcp-consent-client"
              name={request.clientName}
              host={request.clientHost}
            />
            <p className={styles.text}>
              It will be able to use {resolvedAppName} as you, through the tools
              this app makes available to agents.
            </p>
            {request.scopes.length > 0 && (
              <ScopeChecklist
                scopes={request.scopes}
                selected={consent.selectedScopes}
                onChange={consent.setSelectedScopes}
                disabled={isSubmitting}
                legend="Allow it to:"
              />
            )}
            {options.hasDestructiveTools && (
              <ConfirmationToggle
                checked={consent.requireConfirmation}
                onChange={consent.setRequireConfirmation}
                disabled={isSubmitting}
              />
            )}
            <p className={styles.muted}>
              Only allow agents you trust. You can change this or disconnect it
              at any time.
            </p>
            {consent.submission.status === "error" && (
              <FormMessageError role="alert">
                {consent.submission.error.message}
              </FormMessageError>
            )}
            <DecisionButtons
              classPrefix="wasp-mcp-consent"
              disabled={isSubmitting}
              isApproveDisabled={
                !consent.isApproveReady ||
                (request.scopes.length > 0 &&
                  consent.selectedScopes.length === 0)
              }
              onApprove={consent.approve}
              onDeny={consent.deny}
            />
          </>
        )}
      </Shell>
    );
  };
}
