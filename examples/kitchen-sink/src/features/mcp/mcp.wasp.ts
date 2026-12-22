import { page, route, type Spec } from "@wasp/spec";
import { ConsentPage } from "./ConsentPage" with { type: "ref" };

export const mcpConfig = {
  instructions: "Kitchen Sink keeps tasks. Use get_tasks first.",
  consentRoute: "McpConsentRoute",
};

export const mcpSpec: Spec = [
  route(
    "McpConsentRoute",
    "/oauth/authorize",
    page(ConsentPage, { authRequired: true }),
  ),
];
