import { z } from "zod";
import type { McpAppEndpoint, McpAppEndpoints } from "../appEndpoints";

const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

const approveAuthorizationBodySchema = authorizeQueryBodySchema.extend({
  scopes: z.array(z.string()),
});

export type AuthorizeQueryBody = z.input<typeof authorizeQueryBodySchema>;

export type ApproveAuthorizationBody = z.input<
  typeof approveAuthorizationBodySchema
>;

export const appEndpointSchemas = {
  "authorize/describe": authorizeQueryBodySchema,
  "authorize/approve": approveAuthorizationBodySchema,
  "authorize/deny": authorizeQueryBodySchema,
} satisfies {
  [E in McpAppEndpoint]: z.ZodType<unknown, McpAppEndpoints[E]["body"]>;
};
