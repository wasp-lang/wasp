import { z } from "zod";
import type { McpAppEndpoint, McpAppEndpoints } from "../appEndpoints";
import { makeClientId } from "./ids";

const emptyBodySchema = z.object({});

const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

const approveAuthorizationBodySchema = authorizeQueryBodySchema.extend({
  scopes: z.array(z.string()),
});

const clientIdSchema = z.string().transform(makeClientId);

const revokeConnectionBodySchema = z.object({
  clientId: clientIdSchema,
});

const updateConnectionBodySchema = revokeConnectionBodySchema.extend({
  scopes: z.array(z.string()).optional(),
});

export type AuthorizeQueryBody = z.input<typeof authorizeQueryBodySchema>;

export type ApproveAuthorizationBody = z.input<
  typeof approveAuthorizationBodySchema
>;

export type RevokeConnectionBody = z.input<typeof revokeConnectionBodySchema>;

export type UpdateConnectionBody = z.input<typeof updateConnectionBodySchema>;

export const appEndpointSchemas = {
  "authorize/describe": authorizeQueryBodySchema,
  "authorize/approve": approveAuthorizationBodySchema,
  "authorize/deny": authorizeQueryBodySchema,
  "connections/list": emptyBodySchema,
  "connections/update": updateConnectionBodySchema,
  "connections/revoke": revokeConnectionBodySchema,
} satisfies {
  [E in McpAppEndpoint]: z.ZodType<unknown, McpAppEndpoints[E]["body"]>;
};
