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
import type { ConnectionSummary, ScopeOption } from "../types";
import type { McpHooks } from "./hooks";
import styles from "./McpComponents.module.css";

export type McpCustomizationOptions = Pick<
  CustomizationOptions,
  "logo" | "appearance"
>;

export type CreateMcpComponentsOptions = {
  defaultAppName?: string;
  mcpServerUrl: string;
};

export function createMcpComponents(
  { useMcpConsent, useMcpConnections }: McpHooks,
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
                      isBusy={busyClientIds.has(connection.clientId)}
                      onUpdateScopes={(nextScopes) =>
                        updateScopes(connection.clientId, nextScopes)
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

  return { McpConsentForm, McpConnections };
}

function ConnectionItem({
  connection,
  scopes,
  isBusy,
  onUpdateScopes,
  onRevoke,
}: {
  connection: ConnectionSummary;
  scopes: ScopeOption[];
  isBusy: boolean;
  onUpdateScopes: (nextScopes: string[]) => void;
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
  disabled,
  isApproveDisabled,
  onApprove,
  onDeny,
}: {
  classPrefix: string;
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
        Allow
      </SubmitButton>
    </div>
  );
}
