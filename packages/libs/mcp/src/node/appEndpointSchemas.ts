import { z } from "zod";
import { makeActionId, makeClientId } from "./ids";

export const emptyBodySchema = z.object({});

export const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

export type AuthorizeQueryBody = z.input<typeof authorizeQueryBodySchema>;

export const approveAuthorizationBodySchema = authorizeQueryBodySchema.extend({
  scopes: z.array(z.string()),
  requireConfirmation: z.boolean(),
});

export type ApproveAuthorizationBody = z.input<
  typeof approveAuthorizationBodySchema
>;

const clientIdSchema = z.string().transform(makeClientId);

export const revokeConnectionBodySchema = z.object({
  clientId: clientIdSchema,
});

export type RevokeConnectionBody = z.input<typeof revokeConnectionBodySchema>;

export const updateConnectionBodySchema = revokeConnectionBodySchema.extend({
  scopes: z.array(z.string()).optional(),
  requireConfirmation: z.boolean().optional(),
});

export type UpdateConnectionBody = z.input<typeof updateConnectionBodySchema>;

export const actionIdBodySchema = z.object({
  actionId: z.string().transform(makeActionId),
});

export type ActionIdBody = z.input<typeof actionIdBodySchema>;
