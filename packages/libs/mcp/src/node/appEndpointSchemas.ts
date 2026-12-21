import { z } from "zod";
import type { McpAppEndpoint, McpAppEndpoints } from "../appEndpoints";

const authorizeQueryBodySchema = z.object({
  query: z.string(),
});

export type AuthorizeQueryBody = z.input<typeof authorizeQueryBodySchema>;

export const appEndpointSchemas = {
  "authorize/describe": authorizeQueryBodySchema,
  "authorize/approve": authorizeQueryBodySchema,
  "authorize/deny": authorizeQueryBodySchema,
} satisfies {
  [E in McpAppEndpoint]: z.ZodType<unknown, McpAppEndpoints[E]["body"]>;
};
