import type { UseQueryResult } from "@tanstack/react-query";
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
import type {
  ConnectionSummary,
  PendingActionSummary,
  ScopeOption,
} from "../types";
import type { McpHooks, SubmissionState } from "./hooks";
import styles from "./McpComponents.module.css";

export type McpCustomizationOptions = Pick<
  CustomizationOptions,
  "logo" | "appearance"
>;

export type CreateMcpComponentsOptions = {
  defaultAppName?: string;
  mcpServerUrl: string;
  hasDestructiveTools: boolean;
};

export function createMcpComponents(
  { useMcpConsent, useMcpConnections, useMcpConfirmAction }: McpHooks,
  options: CreateMcpComponentsOptions,
) {
  function McpConsentForm({
    appName,
    logo,
    appearance,
  }: { appName?: string } & McpCustomizationOptions) {
    const consent = useMcpConsent();
    const resolvedAppName = appName ?? options.defaultAppName ?? "your account";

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
                disabled={consent.submission.status === "submitting"}
                legend="Allow it to:"
              />
            )}
            {options.hasDestructiveTools && (
              <ConfirmationToggle
                checked={consent.requireConfirmation}
                onChange={consent.setRequireConfirmation}
                disabled={consent.submission.status === "submitting"}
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
              disabled={consent.submission.status === "submitting"}
              isApproveDisabled={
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

  function McpConnections({
    appearance,
  }: Pick<McpCustomizationOptions, "appearance">) {
    const {
      connections: connectionsQuery,
      busyClientIds,
      changeError,
      updateScopes,
      updateRequireConfirmation,
      revoke,
    } = useMcpConnections();

    return (
      <Shell
        className="wasp-mcp-connections"
        appearance={appearance}
        query={connectionsQuery}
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
              <code className={styles.code}>{options.mcpServerUrl}</code>
            </section>
            <section className={styles.container}>
              <h2 className={styles.sectionTitle}>Connected agents</h2>
              {changeError && (
                <FormMessageError role="alert">
                  {changeError.message}
                </FormMessageError>
              )}
              {connections.length === 0 ? (
                <p className={styles.muted}>No agents are connected.</p>
              ) : (
                <ul className={clsx("wasp-mcp-connection-list", styles.list)}>
                  {connections.map((connection) => (
                    <ConnectionItem
                      key={connection.clientId}
                      connection={connection}
                      scopes={scopes}
                      hasDestructiveTools={options.hasDestructiveTools}
                      isBusy={busyClientIds.has(connection.clientId)}
                      onUpdateScopes={(nextScopes) =>
                        updateScopes(connection.clientId, nextScopes)
                      }
                      onUpdateRequireConfirmation={(requireConfirmation) =>
                        updateRequireConfirmation(
                          connection.clientId,
                          requireConfirmation,
                        )
                      }
                      onRevoke={() => revoke(connection.clientId)}
                    />
                  ))}
                </ul>
              )}
            </section>
          </>
        )}
      </Shell>
    );
  }

  function McpConfirmAction({ logo, appearance }: McpCustomizationOptions) {
    const confirm = useMcpConfirmAction();

    return (
      <Shell
        className="wasp-mcp-confirm"
        logo={logo}
        appearance={appearance}
        query={confirm.action}
        loadingText="Loading the request…"
        errorTitle="Can't show this request"
      >
        {(action) => (
          <ConfirmActionBody
            action={action}
            submission={confirm.submission}
            onApprove={confirm.approve}
            onDeny={confirm.deny}
          />
        )}
      </Shell>
    );
  }

  return { McpConsentForm, McpConnections, McpConfirmAction };
}

function ConnectionItem({
  connection,
  scopes,
  hasDestructiveTools,
  isBusy,
  onUpdateScopes,
  onUpdateRequireConfirmation,
  onRevoke,
}: {
  connection: ConnectionSummary;
  scopes: ScopeOption[];
  hasDestructiveTools: boolean;
  isBusy: boolean;
  onUpdateScopes: (nextScopes: string[]) => void;
  onUpdateRequireConfirmation: (requireConfirmation: boolean) => void;
  onRevoke: () => void;
}) {
  const availableScopes = scopes.filter((option) =>
    connection.requestedScopes.includes(option.scope),
  );

  return (
    <li className={clsx("wasp-mcp-connection", styles.connection)}>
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
          <ScopeChecklist
            scopes={availableScopes}
            selected={connection.scopes}
            onChange={onUpdateScopes}
            disabled={isBusy}
            legend={`What ${connection.clientName} can do`}
          />
        )}
        {hasDestructiveTools && (
          <ConfirmationToggle
            checked={connection.requireConfirmation}
            onChange={onUpdateRequireConfirmation}
            disabled={isBusy}
          />
        )}
      </div>
      <button
        type="button"
        className={clsx("wasp-mcp-connection-revoke", styles.smallButton)}
        aria-label={`Disconnect ${connection.clientName}`}
        disabled={isBusy}
        onClick={onRevoke}
      >
        Disconnect
      </button>
    </li>
  );
}

function ConfirmActionBody({
  action,
  submission,
  onApprove,
  onDeny,
}: {
  action: PendingActionSummary;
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
          {new Date(action.expiresAt).toLocaleTimeString()}.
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

function formatOutcomeMessage(
  action: Exclude<PendingActionSummary, { status: "pending" }>,
): {
  title: string;
  text: string;
  isError: boolean;
} {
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
        onChange={(event) => onChange(event.target.checked)}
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

function formatDate(isoDate: string): string {
  return new Date(isoDate).toLocaleDateString();
}

function Shell<Data>({
  className,
  logo,
  appearance,
  query,
  loadingText,
  errorTitle,
  children,
}: McpCustomizationOptions & {
  className: string;
  query: UseQueryResult<Data, Error>;
  loadingText: string;
  errorTitle: string;
  children: (data: Data) => React.ReactNode;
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
      {query.isLoading && <Message role="status">{loadingText}</Message>}
      {query.isError && (
        <>
          {errorTitle && <h2 className={styles.title}>{errorTitle}</h2>}
          <FormMessageError role="alert">
            {query.error.message}
          </FormMessageError>
        </>
      )}
      {query.isSuccess && children(query.data)}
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

function ScopeChecklist({
  scopes,
  selected,
  onChange,
  disabled,
  legend,
}: {
  scopes: ScopeOption[];
  selected: string[];
  onChange: (selected: string[]) => void;
  disabled?: boolean;
  legend: string;
}) {
  const definitions = React.useMemo(
    () =>
      Object.fromEntries(
        scopes.map((option) => [
          option.scope,
          { label: option.label, implies: option.implies },
        ]),
      ),
    [scopes],
  );

  return (
    <fieldset
      className={clsx("wasp-mcp-scopes", styles.checkboxList)}
      disabled={disabled}
    >
      <legend className={styles.legend}>{legend}</legend>
      {scopes.map((option) => (
        <label
          key={option.scope}
          className={clsx("wasp-mcp-scope", styles.checkboxOption)}
        >
          <input
            type="checkbox"
            className={styles.checkbox}
            checked={selected.includes(option.scope)}
            onChange={(event) =>
              onChange(
                toggleScope(
                  definitions,
                  selected,
                  option.scope,
                  event.target.checked,
                ),
              )
            }
          />
          <span>
            {option.label}
            {option.description && (
              <span className={styles.hint}>{option.description}</span>
            )}
          </span>
        </label>
      ))}
    </fieldset>
  );
}

function DecisionButtons({
  classPrefix,
  approveLabel = "Allow",
  disabled,
  isApproveDisabled,
  onApprove,
  onDeny,
}: {
  classPrefix: string;
  approveLabel?: string;
  disabled: boolean;
  isApproveDisabled?: boolean;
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
        disabled={disabled || isApproveDisabled}
        onClick={onApprove}
      >
        {approveLabel}
      </SubmitButton>
    </div>
  );
}
