import { z } from "zod";

export const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

export type AuthorizeQueryBody = z.infer<typeof authorizeQueryBodySchema>;

export const approveAuthorizationBodySchema = authorizeQueryBodySchema.extend({
  scopes: z.array(z.string()),
});

export type ApproveAuthorizationBody = z.infer<
  typeof approveAuthorizationBodySchema
>;
