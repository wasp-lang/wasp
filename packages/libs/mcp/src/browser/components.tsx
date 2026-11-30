import {
  clsx,
  FormMessageError,
  Message,
  SubmitButton,
  tokenObjToCSSVars,
  type CustomizationOptions,
} from "@wasp/lib-sdk-core/browser";
import * as React from "react";
import type { McpAppCall } from "../appEndpoints";
import { toggleScope } from "../scopes";
import type { ScopeView } from "../views";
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

export type McpComponentsOptions = {
  /** Calls the app's `/mcp-app` endpoints in the user's session. */
  call: McpAppCall;
};

const errorMessage = (e: unknown) =>
  e instanceof Error ? e.message : "Something went wrong.";

type Loadable<T> =
  | { status: "loading" }
  | { status: "ready"; data: T }
  | { status: "error"; message: string };

/** Loads once on mount. */
function useLoad<T>(load: () => Promise<T>) {
  const [state, setState] = React.useState<Loadable<T>>({ status: "loading" });
  React.useEffect(() => {
    load()
      .then((data) => setState({ status: "ready", data }))
      .catch((e) => setState({ status: "error", message: errorMessage(e) }));
    // Loads once: `load` only reads values fixed for the page's lifetime.
  }, []);
  return { state };
}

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
  onDecide,
}: {
  classPrefix: string;
  approveLabel: string;
  disabled: boolean;
  approveDisabled?: boolean;
  onDecide: (decision: "approve" | "deny") => void;
}) {
  return (
    <div className={clsx(`${classPrefix}-actions`, styles.actions)}>
      <button
        type="button"
        className={clsx(`${classPrefix}-deny`, styles.secondaryButton)}
        disabled={disabled}
        onClick={() => onDecide("deny")}
      >
        Deny
      </button>
      <SubmitButton
        type="button"
        className={`${classPrefix}-approve`}
        disabled={disabled || approveDisabled}
        onClick={() => onDecide("approve")}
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

/** The consent component, bound to the app's endpoints. */
export function createMcpComponents({ call }: McpComponentsOptions) {
  /**
   * The consent screen MCP clients send users to. Render it on the page that
   * `app.mcp.consentRoute` points to. It shows which app is asking (and its
   * verified domain), what it may do, and lets the user allow or deny it.
   */
  function McpConsentForm({
    appName,
    logo,
    appearance,
  }: { appName?: string } & McpCustomizationOptions) {
    // The consent page is the OAuth authorization endpoint: the request is its query.
    const query = React.useMemo(() => window.location.search, []);
    const [selectedScopes, setSelectedScopes] = React.useState<string[]>([]);
    const [submitting, setSubmitting] = React.useState(false);
    const [submitError, setSubmitError] = React.useState<string | null>(null);

    const { state } = useLoad(async () => {
      const request = await call("authorize/describe", { query });
      // Problems the client should hear about go back to it. A bad client or
      // redirect URI throws instead, so it's shown here and never redirected.
      if (!request.ok) {
        window.location.assign(request.redirectTo);
        return new Promise<never>(() => {});
      }
      // What the client asked for, plus what this user already granted it.
      const existing = request.existingConnection?.scopes ?? [];
      setSelectedScopes(
        request.scopes
          .map((s) => s.scope)
          .filter(
            (s) => request.requestedScopes.includes(s) || existing.includes(s),
          ),
      );
      return request;
    });

    async function decide(decision: "approve" | "deny") {
      setSubmitting(true);
      setSubmitError(null);
      try {
        const { redirectTo } =
          decision === "approve"
            ? await call("authorize/approve", {
                query,
                scopes: selectedScopes,
              })
            : await call("authorize/deny", { query });
        window.location.assign(redirectTo);
      } catch (e) {
        setSubmitting(false);
        setSubmitError(errorMessage(e));
      }
    }

    return (
      <Shell
        className="wasp-mcp-consent"
        logo={logo}
        appearance={appearance}
        state={state}
        loadingText="Checking the request…"
        errorTitle="This app can't connect"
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
              the tools this app makes available to AI agents.
            </p>
            {request.scopes.length > 0 && (
              <ScopeChecklist
                scopes={request.scopes}
                selected={selectedScopes}
                onChange={setSelectedScopes}
                disabled={submitting}
                legend="Allow it to:"
              />
            )}
            <p className={styles.muted}>Only allow apps you trust.</p>
            {submitError && (
              <FormMessageError role="alert">{submitError}</FormMessageError>
            )}
            <DecisionButtons
              classPrefix="wasp-mcp-consent"
              approveLabel="Allow"
              disabled={submitting}
              // With scopes, allowing nothing would connect a client that can't do anything.
              approveDisabled={
                request.scopes.length > 0 && selectedScopes.length === 0
              }
              onDecide={decide}
            />
          </>
        )}
      </Shell>
    );
  }

  return { McpConsentForm };
}
