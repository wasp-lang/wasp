import { z } from "zod";
import type { McpAppEndpoint, McpAppEndpoints } from "../appEndpoints";
import { makeActionId, makeClientId } from "./ids";

const emptyBodySchema = z.object({});

const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

const approveAuthorizationBodySchema = authorizeQueryBodySchema.extend({
  scopes: z.array(z.string()),
  requireConfirmation: z.boolean(),
});

const clientIdSchema = z.string().transform(makeClientId);

const revokeConnectionBodySchema = z.object({
  clientId: clientIdSchema,
});

const updateConnectionBodySchema = revokeConnectionBodySchema.extend({
  scopes: z.array(z.string()).optional(),
  requireConfirmation: z.boolean().optional(),
});

const actionIdBodySchema = z.object({
  actionId: z.string().transform(makeActionId),
});

export type AuthorizeQueryBody = z.input<typeof authorizeQueryBodySchema>;

export type ApproveAuthorizationBody = z.input<
  typeof approveAuthorizationBodySchema
>;

export type RevokeConnectionBody = z.input<typeof revokeConnectionBodySchema>;

export type UpdateConnectionBody = z.input<typeof updateConnectionBodySchema>;

export type ActionIdBody = z.input<typeof actionIdBodySchema>;

export const appEndpointSchemas = {
  "authorize/describe": authorizeQueryBodySchema,
  "authorize/approve": approveAuthorizationBodySchema,
  "authorize/deny": authorizeQueryBodySchema,
  "connections/list": emptyBodySchema,
  "connections/update": updateConnectionBodySchema,
  "connections/revoke": revokeConnectionBodySchema,
  "actions/get": actionIdBodySchema,
  "actions/approve": actionIdBodySchema,
  "actions/deny": actionIdBodySchema,
} satisfies {
  [E in McpAppEndpoint]: z.ZodType<unknown, McpAppEndpoints[E]["body"]>;
};
