import { z } from "zod";

export const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

export type AuthorizeQueryBody = z.infer<typeof authorizeQueryBodySchema>;

export const approveAuthorizationBodySchema = z.object({
  query: z.string(),
  scopes: z.array(z.string()),
  requireConfirmation: z.boolean(),
});

export type ApproveAuthorizationBody = z.infer<
  typeof approveAuthorizationBodySchema
>;

export const updateConnectionBodySchema = z.object({
  clientId: z.string(),
  scopes: z.array(z.string()).optional(),
  requireConfirmation: z.boolean().optional(),
});

export type UpdateConnectionBody = z.infer<typeof updateConnectionBodySchema>;

export const revokeConnectionBodySchema = z.object({
  clientId: z.string(),
});

export type RevokeConnectionBody = z.infer<typeof revokeConnectionBodySchema>;

export const actionIdBodySchema = z.object({
  actionId: z.string(),
});

export type ActionIdBody = z.infer<typeof actionIdBodySchema>;
