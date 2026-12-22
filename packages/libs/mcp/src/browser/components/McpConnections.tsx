import { clsx, FormMessageError } from "@wasp/lib-client";
import type { ConnectionSummary } from "../../connections";
import type { ScopeOption } from "../../scopes";
import type { McpHooks } from "../hooks";
import styles from "../McpComponents.module.css";
import type { CreateMcpComponentsOptions } from "./index";
import {
  ConfirmationToggle,
  ScopeChecklist,
  Shell,
  type McpCustomizationOptions,
} from "./shared";

export function createMcpConnections(
  useMcpConnections: McpHooks["useMcpConnections"],
  options: CreateMcpComponentsOptions,
) {
  return function McpConnections({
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
    const mcpServerUrl = options.useMcpServerUrl();

    return (
      <Shell
        className="wasp-mcp-connections"
        appearance={appearance}
        query={connectionsQuery}
        loadingText="Loading…"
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
  };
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
        {availableScopes.length > 0 && (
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

function formatDate(isoDate: string): string {
  return new Date(isoDate).toLocaleDateString();
}
