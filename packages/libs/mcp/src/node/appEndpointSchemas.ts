import { z } from "zod";
import { makeClientId } from "./ids";

export const emptyBodySchema = z.object({});

export const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

export type AuthorizeQueryBody = z.input<typeof authorizeQueryBodySchema>;

export const approveAuthorizationBodySchema = authorizeQueryBodySchema.extend({
  scopes: z.array(z.string()),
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
});

export type UpdateConnectionBody = z.input<typeof updateConnectionBodySchema>;
