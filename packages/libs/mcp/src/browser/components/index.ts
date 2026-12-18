import type { McpHooks } from "../hooks";
import { createMcpConnections } from "./McpConnections";
import { createMcpConsentForm } from "./McpConsentForm";

export type { McpCustomizationOptions } from "./shared";

export type CreateMcpComponentsOptions = {
  defaultAppName?: string;
  mcpServerUrl: string;
};

export function createMcpComponents(
  { useMcpConsent, useMcpConnections }: McpHooks,
  options: CreateMcpComponentsOptions,
) {
  const McpConsentForm = createMcpConsentForm(useMcpConsent, options);
  const McpConnections = createMcpConnections(useMcpConnections, options);
  return { McpConsentForm, McpConnections };
}
