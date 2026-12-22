import type { McpHooks } from "../hooks";
import { createMcpConfirmAction } from "./McpConfirmAction";
import { createMcpConnections } from "./McpConnections";
import { createMcpConsentForm } from "./McpConsentForm";

export type { McpCustomizationOptions } from "./shared";

export type CreateMcpComponentsOptions = {
  defaultAppName?: string;
  /** The URL of the app's MCP server, which can change after hydration. */
  useMcpServerUrl: () => string;
  hasDestructiveTools: boolean;
};

export function createMcpComponents(
  { useMcpConsent, useMcpConnections, useMcpConfirmAction }: McpHooks,
  options: CreateMcpComponentsOptions,
) {
  const McpConsentForm = createMcpConsentForm(useMcpConsent, options);
  const McpConnections = createMcpConnections(useMcpConnections, options);
  const McpConfirmAction = createMcpConfirmAction(useMcpConfirmAction);
  return { McpConsentForm, McpConnections, McpConfirmAction };
}
