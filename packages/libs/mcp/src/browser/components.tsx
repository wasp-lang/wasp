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
import type { ScopeOption } from "../types";
import type { McpHooks } from "./hooks";
import styles from "./McpComponents.module.css";

export type McpCustomizationOptions = Pick<
  CustomizationOptions,
  "logo" | "appearance"
>;

export type CreateMcpComponentsOptions = {
  defaultAppName?: string;
};

export function createMcpComponents(
  { useMcpConsent }: McpHooks,
  options: CreateMcpComponentsOptions = {},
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
            <p className={styles.muted}>Only allow agents you trust.</p>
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

  return { McpConsentForm };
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
