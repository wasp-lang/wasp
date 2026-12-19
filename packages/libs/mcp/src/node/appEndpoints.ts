import { HttpError } from "@wasp/lib-sdk-core";
import express, {
  type Request as ExpressRequest,
  type Response as ExpressResponse,
  type Router,
} from "express";
import type { z } from "zod";
import type { McpAppEndpoint, McpAppEndpoints } from "../appEndpoints";
import { appEndpointSchemas } from "./appEndpointSchemas";
import { makeUserId, type UserId } from "./ids";
import {
  approveAuthorization,
  denyAuthorization,
  describeAuthorizeRequest,
  parseAuthorizeParams,
} from "./oauth/authorize";
import type { McpRuntimeBase } from "./runtime";

export type CreateAppRouterOptions = {
  getUserId: (req: ExpressRequest) => Promise<string> | string;
};

type EndpointHandlers = {
  [E in McpAppEndpoint]: (
    userId: UserId,
    body: z.output<(typeof appEndpointSchemas)[E]>,
  ) => Promise<McpAppEndpoints[E]["result"]>;
};

export function createAppRouter(
  runtime: McpRuntimeBase,
  { getUserId }: CreateAppRouterOptions,
): Router {
  const router = express.Router();

  const handlers: EndpointHandlers = {
    "authorize/describe": (_userId, body) =>
      describeAuthorizeRequest(runtime, parseAuthorizeParams(body.query)),
    "authorize/approve": (userId, body) =>
      approveAuthorization(runtime, userId, {
        params: parseAuthorizeParams(body.query),
      }),
    "authorize/deny": (_userId, body) =>
      denyAuthorization(runtime, {
        params: parseAuthorizeParams(body.query),
      }),
  };

  for (const endpoint of Object.keys(handlers) as McpAppEndpoint[]) {
    registerEndpoint(
      router,
      endpoint,
      appEndpointSchemas[endpoint],
      handlers[endpoint],
      getUserId,
    );
  }

  return router;
}

function registerEndpoint<E extends McpAppEndpoint>(
  router: Router,
  endpoint: E,
  schema: (typeof appEndpointSchemas)[E],
  handle: EndpointHandlers[E],
  getUserId: CreateAppRouterOptions["getUserId"],
): void {
  router.post(
    `/${endpoint}`,
    async (req: ExpressRequest, res: ExpressResponse) => {
      const userId = makeUserId(await getUserId(req));
      const body = parseBody(schema, req.body);
      res.json(await handle(userId, body));
    },
  );
}

function parseBody<Schema extends z.ZodType>(
  schema: Schema,
  body: unknown,
): z.infer<Schema> {
  const result = schema.safeParse(body ?? {});
  if (!result.success) {
    throw new HttpError(400, "Invalid request body.");
  }
  return result.data;
}
