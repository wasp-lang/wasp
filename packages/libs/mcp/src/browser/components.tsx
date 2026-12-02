import {
  clsx,
  FormMessageError,
  Message,
  SubmitButton,
  tokenObjToCSSVars,
  type CustomizationOptions,
} from "@wasp/lib-sdk-core/browser";
import * as React from "react";
import { toggleScope } from "../scopes";
import type { PendingActionView, ScopeView } from "../views";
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
  approveDisabled,
  onApprove,
  onDeny,
}: {
  classPrefix: string;
  approveLabel: string;
  disabled: boolean;
  approveDisabled?: boolean;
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
        disabled={disabled || approveDisabled}
        onClick={onApprove}
      >
        {approveLabel}
      </SubmitButton>
    </div>
  );
}

const toDefinitions = (scopes: ScopeView[]) =>
  Object.fromEntries(
    scopes.map((s) => [s.scope, { label: s.label, implies: s.implies }]),
  );

/**
 * One checkbox per scope. Ticking a scope ticks what it implies; unticking one
 * unticks the scopes that imply it.
 */
function ScopeChecklist({
  scopes,
  selected,
  onChange,
  disabled,
  legend,
}: {
  scopes: ScopeView[];
  selected: string[];
  onChange: (selected: string[]) => void;
  disabled?: boolean;
  legend: string;
}) {
  const definitions = React.useMemo(() => toDefinitions(scopes), [scopes]);
  return (
    <fieldset
      className={clsx("wasp-mcp-scopes", styles.checkboxList)}
      disabled={disabled}
    >
      <legend className={styles.legend}>{legend}</legend>
      {scopes.map((scope) => (
        <label
          key={scope.scope}
          className={clsx("wasp-mcp-scope", styles.checkboxOption)}
        >
          <input
            type="checkbox"
            className={styles.checkbox}
            checked={selected.includes(scope.scope)}
            onChange={(e) =>
              onChange(
                toggleScope(
                  definitions,
                  selected,
                  scope.scope,
                  e.target.checked,
                ),
              )
            }
          />
          <span>
            {scope.label}
            {scope.description && (
              <span className={styles.hint}>{scope.description}</span>
            )}
          </span>
        </label>
      ))}
    </fieldset>
  );
}

export type McpComponentsOptions = McpHooks & {
  /** The URL users add to their agent, shown on the connections page. */
  mcpServerUrl: string;
  /** Whether any tool waits for approval, which is when "Ask me before…" means something. */
  hasDestructiveTools: boolean;
};

/** On means the agent's destructive tool calls wait for the user's approval. */
function ConfirmationToggle({
  checked,
  onChange,
  disabled,
}: {
  checked: boolean;
  onChange: (checked: boolean) => void;
  disabled?: boolean;
}) {
  return (
    <label
      className={clsx("wasp-mcp-require-confirmation", styles.checkboxOption)}
    >
      <input
        type="checkbox"
        className={styles.checkbox}
        checked={checked}
        disabled={disabled}
        onChange={(e) => onChange(e.target.checked)}
      />
      <span>
        Ask me before it does anything that can't be undone
        <span className={styles.hint}>
          Like deleting something. You approve each one in this app.
        </span>
      </span>
    </label>
  );
}

const formatDate = (iso: string) => new Date(iso).toLocaleDateString();

/** The default MCP pages, as views over the hooks. */
export function createMcpComponents({
  useMcpConsent,
  useMcpConnections,
  useMcpConfirmAction,
  mcpServerUrl,
  hasDestructiveTools,
}: McpComponentsOptions) {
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
            {request.scopes.length > 0 && (
              <ScopeChecklist
                scopes={request.scopes}
                selected={consent.selectedScopes}
                onChange={consent.setSelectedScopes}
                disabled={consent.submitting}
                legend="Allow it to:"
              />
            )}
            {hasDestructiveTools && (
              <ConfirmationToggle
                checked={consent.requireConfirmation}
                onChange={consent.setRequireConfirmation}
                disabled={consent.submitting}
              />
            )}
            <p className={styles.muted}>
              Only allow agents you trust. You can change this or disconnect it
              at any time.
            </p>
            {consent.submitError && (
              <FormMessageError role="alert">
                {consent.submitError}
              </FormMessageError>
            )}
            <DecisionButtons
              classPrefix="wasp-mcp-consent"
              approveLabel="Allow"
              disabled={consent.submitting}
              // With scopes, allowing nothing would connect an agent that can't do anything.
              approveDisabled={
                request.scopes.length > 0 && consent.selectedScopes.length === 0
              }
              onApprove={consent.approve}
              onDeny={consent.deny}
            />
          </>
        )}
      </Shell>
    );
  }

  /**
   * The user's connected agents, each with a Disconnect button and, if the
   * app declares scopes, what it's allowed. Plus the MCP URL to connect a new one.
   */
  function McpConnections({
    appearance,
  }: Pick<McpCustomizationOptions, "appearance">) {
    const {
      connections: state,
      busy,
      changeError,
      updateScopes,
      updateRequireConfirmation,
      revoke,
    } = useMcpConnections();

    return (
      <Shell
        className="wasp-mcp-connections"
        appearance={appearance}
        state={state}
        loadingText="Loading…"
        errorTitle=""
      >
        {({ connections, scopes }) => (
          <>
            <section
              className={clsx("wasp-mcp-connect-card", styles.container)}
            >
              <h2 className={styles.sectionTitle}>Connect an agent</h2>
              <p className={styles.text}>
                Add this URL as a custom connector (MCP server) in your agent:
              </p>
              <code className={styles.code}>{mcpServerUrl}</code>
            </section>
            <section className={styles.container}>
              <h2 className={styles.sectionTitle}>Connected agents</h2>
              {changeError && (
                <FormMessageError role="alert">{changeError}</FormMessageError>
              )}
              {connections.length === 0 ? (
                <p className={styles.muted}>No agents are connected.</p>
              ) : (
                <ul className={clsx("wasp-mcp-connection-list", styles.list)}>
                  {connections.map((connection) => {
                    const isBusy = busy.has(connection.clientId);
                    return (
                      <li
                        key={connection.clientId}
                        className={clsx(
                          "wasp-mcp-connection",
                          styles.connection,
                        )}
                      >
                        <div className={styles.connectionBody}>
                          <div>
                            <strong>{connection.clientName}</strong>
                            <p className={styles.muted}>
                              {connection.clientHost} · connected{" "}
                              {formatDate(connection.createdAt)}
                              {connection.lastUsedAt
                                ? ` · last used ${formatDate(connection.lastUsedAt)}`
                                : ""}
                            </p>
                          </div>
                          {scopes.length > 0 && (
                            // Only what the agent asked for: a user can narrow or restore, never exceed it.
                            <ScopeChecklist
                              scopes={scopes.filter((s) =>
                                connection.requestedScopes.includes(s.scope),
                              )}
                              selected={connection.scopes}
                              onChange={(next) =>
                                updateScopes(connection.clientId, next)
                              }
                              disabled={isBusy}
                              legend={`What ${connection.clientName} can do`}
                            />
                          )}
                          {hasDestructiveTools && (
                            <ConfirmationToggle
                              checked={connection.requireConfirmation}
                              onChange={(requireConfirmation) =>
                                updateRequireConfirmation(
                                  connection.clientId,
                                  requireConfirmation,
                                )
                              }
                              disabled={isBusy}
                            />
                          )}
                        </div>
                        <button
                          type="button"
                          className={clsx(
                            "wasp-mcp-connection-revoke",
                            styles.smallButton,
                          )}
                          aria-label={`Disconnect ${connection.clientName}`}
                          disabled={isBusy}
                          onClick={() => revoke(connection.clientId)}
                        >
                          Disconnect
                        </button>
                      </li>
                    );
                  })}
                </ul>
              )}
            </section>
          </>
        )}
      </Shell>
    );
  }

  /**
   * The page where users approve or deny a destructive tool call. Render it
   * on the page that `app.mcp.confirmRoute` points to; it reads the action
   * from the URL. Approving runs the tool right away, once.
   */
  function McpConfirmAction({ logo, appearance }: McpCustomizationOptions) {
    const confirm = useMcpConfirmAction();

    return (
      <Shell
        className="wasp-mcp-confirm"
        logo={logo}
        appearance={appearance}
        state={confirm.action}
        loadingText="Loading the request…"
        errorTitle="Can't show this request"
      >
        {(action) => (
          <ConfirmBody
            action={action}
            submitting={confirm.submitting}
            submitError={confirm.submitError}
            onApprove={confirm.approve}
            onDeny={confirm.deny}
          />
        )}
      </Shell>
    );
  }

  return { McpConsentForm, McpConnections, McpConfirmAction };
}

function ConfirmBody({
  action,
  submitting,
  submitError,
  onApprove,
  onDeny,
}: {
  action: PendingActionView;
  submitting: boolean;
  submitError: string | null;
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
          {new Date(action.expiresAt).toLocaleTimeString()}.
        </p>
        {submitError && (
          <FormMessageError role="alert">{submitError}</FormMessageError>
        )}
        <DecisionButtons
          classPrefix="wasp-mcp-confirm"
          approveLabel="Approve"
          disabled={submitting}
          onApprove={onApprove}
          onDeny={onDeny}
        />
      </>
    );
  }

  const outcome = outcomeMessage(action);
  return (
    <>
      <h2 className={styles.title}>{outcome.title}</h2>
      {summary}
      {outcome.error ? (
        <FormMessageError role="alert">{outcome.text}</FormMessageError>
      ) : (
        <p className={styles.text}>{outcome.text}</p>
      )}
    </>
  );
}

function outcomeMessage(action: PendingActionView): {
  title: string;
  text: string;
  error: boolean;
} {
  switch (action.status) {
    case "approved":
      return action.outcome && !action.outcome.ok
        ? {
            title: "Approved, but it failed",
            text: action.outcome.error.message,
            error: true,
          }
        : {
            title: "Approved",
            text: "Done. The agent will see the result.",
            error: false,
          };
    case "denied":
      return {
        title: "Denied",
        text: "Nothing was done. The agent will be told.",
        error: false,
      };
    default:
      return {
        title: "Expired",
        text: "This request expired, so nothing was done.",
        error: false,
      };
  }
}
