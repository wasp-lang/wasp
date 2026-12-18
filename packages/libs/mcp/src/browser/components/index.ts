import type { McpHooks } from "../hooks";
import { createMcpConsentForm } from "./McpConsentForm";

export type { McpCustomizationOptions } from "./shared";

export type CreateMcpComponentsOptions = {
  defaultAppName?: string;
};

export function createMcpComponents(
  { useMcpConsent }: McpHooks,
  options: CreateMcpComponentsOptions = {},
) {
  const McpConsentForm = createMcpConsentForm(useMcpConsent, options);
  return { McpConsentForm };
}
