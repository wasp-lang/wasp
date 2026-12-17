import { z } from "zod";

export const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

export type AuthorizeQueryBody = z.infer<typeof authorizeQueryBodySchema>;
