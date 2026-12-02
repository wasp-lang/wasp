import {
  clsx,
  FormMessageError,
  Message,
  SubmitButton,
  tokenObjToCSSVars,
  type CustomizationOptions,
} from "@wasp/lib-sdk-core/browser";
import * as React from "react";
import { type Loadable, type McpHooks } from "./hooks";
import styles from "./McpComponents.module.css";

/**
 * Styling for the MCP components, the same as the auth forms take: `logo`, and
 * `appearance.colors` / `appearance.fontSizes` (e.g. `brand` colors the Allow
 * button). Every element also has a `wasp-mcp-*` class name.
 */
export type McpCustomizationOptions = Pick<
  CustomizationOptions,
  "logo" | "appearance"
>;

/** Page frame: logo, the loading and load-error states, then the content. */
function Shell<T>({
  className,
  logo,
  appearance,
  state,
  loadingText,
  errorTitle,
  children,
}: McpCustomizationOptions & {
  className: string;
  state: Loadable<T>;
  loadingText: string;
  errorTitle: string;
  children: (data: T) => React.ReactNode;
}) {
  const appearanceStyle = React.useMemo(
    () => ({
      ...tokenObjToCSSVars("color", appearance?.colors ?? {}),
      ...tokenObjToCSSVars("font-size", appearance?.fontSizes ?? {}),
    }),
    [appearance],
  );
  return (
    <div className={clsx(className, styles.container)} style={appearanceStyle}>
      {logo && <img className={styles.logo} src={logo} alt="" />}
      {state.status === "loading" && (
        <Message role="status">{loadingText}</Message>
      )}
      {state.status === "error" && (
        <>
          {errorTitle && <h2 className={styles.title}>{errorTitle}</h2>}
          <FormMessageError role="alert">{state.message}</FormMessageError>
        </>
      )}
      {state.status === "ready" && children(state.data)}
    </div>
  );
}

function ClientPanel({
  className,
  name,
  host,
}: {
  className: string;
  name: string;
  host: string;
}) {
  return (
    <div className={clsx(className, styles.panel)}>
      <strong>{name}</strong>
      <span className={styles.muted}>{host}</span>
    </div>
  );
}

function DecisionButtons({
  classPrefix,
  approveLabel,
  disabled,
  onApprove,
  onDeny,
}: {
  classPrefix: string;
  approveLabel: string;
  disabled: boolean;
  onApprove: () => void;
  onDeny: () => void;
}) {
  return (
    <div className={clsx(`${classPrefix}-actions`, styles.actions)}>
      <button
        type="button"
        className={clsx(`${classPrefix}-deny`, styles.secondaryButton)}
        disabled={disabled}
        onClick={onDeny}
      >
        Deny
      </button>
      <SubmitButton
        type="button"
        className={`${classPrefix}-approve`}
        disabled={disabled}
        onClick={onApprove}
      >
        {approveLabel}
      </SubmitButton>
    </div>
  );
}

/** The default MCP pages, as views over the hooks. */
export function createMcpComponents({ useMcpConsent }: McpHooks) {
  /**
   * The consent screen agents send users to. Render it on the page that
   * `app.mcp.consentRoute` points to. It shows which agent is asking (and its
   * verified domain), what it may do, and lets the user allow or deny it.
   */
  function McpConsentForm({
    appName,
    logo,
    appearance,
  }: { appName?: string } & McpCustomizationOptions) {
    const consent = useMcpConsent();

    return (
      <Shell
        className="wasp-mcp-consent"
        logo={logo}
        appearance={appearance}
        state={consent.request}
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
              It will be able to use {appName ?? "your account"} as you, through
              the tools this app makes available to agents.
            </p>
            <p className={styles.muted}>Only allow agents you trust.</p>
            {consent.submitError && (
              <FormMessageError role="alert">
                {consent.submitError}
              </FormMessageError>
            )}
            <DecisionButtons
              classPrefix="wasp-mcp-consent"
              approveLabel="Allow"
              disabled={consent.submitting}
              onApprove={consent.approve}
              onDeny={consent.deny}
            />
          </>
        )}
      </Shell>
    );
  }

  return { McpConsentForm };
}
