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
import { toggleScope, type ScopeOption } from "../../scopes";
import styles from "../McpComponents.module.css";

export type McpCustomizationOptions = Pick<
  CustomizationOptions,
  "logo" | "appearance"
>;

export function Shell<Data>({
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
  errorTitle?: string;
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

export function ClientPanel({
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

export function ScopeChecklist({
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

export function ConfirmationToggle({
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

export function DecisionButtons({
  classPrefix,
  approveLabel = "Allow",
  disabled,
  isApproveDisabled = false,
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
