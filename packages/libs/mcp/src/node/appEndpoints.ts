import { HttpError } from "@wasp/lib-sdk-core";
import express, {
  type Request as ExpressRequest,
  type Response as ExpressResponse,
  type Router,
} from "express";
import type { z } from "zod";
import type { McpAppEndpoint, McpAppEndpoints } from "../appEndpoints";
import { appEndpointSchemas } from "./appEndpointSchemas";
import type { Confirmations } from "./confirmations";
import { makeUserId, type UserId } from "./ids";
import {
  approveAuthorization,
  denyAuthorization,
  describeAuthorizeRequest,
  parseAuthorizeParams,
} from "./oauth/authorize";
import {
  listConnections,
  listScopeOptions,
  revokeConnection,
  updateConnection,
} from "./oauth/connections";
import type { McpRuntimeBase } from "./runtime";

export type CreateAppRouterOptions = {
  getUserId: (req: ExpressRequest) => Promise<string> | string;
};

type ConfirmationAppActions = Pick<
  Confirmations,
  "getPendingAction" | "approvePendingAction" | "denyPendingAction"
>;

type EndpointBody<E extends McpAppEndpoint> = z.output<
  (typeof appEndpointSchemas)[E]
>;

type EndpointHandlers = {
  [E in McpAppEndpoint]: (
    userId: UserId,
    body: EndpointBody<E>,
  ) => Promise<McpAppEndpoints[E]["result"]>;
};

export function createAppRouter(
  runtime: McpRuntimeBase,
  confirmations: ConfirmationAppActions,
  { getUserId }: CreateAppRouterOptions,
): Router {
  const router = express.Router();

  const handlers: EndpointHandlers = {
    "authorize/describe": (userId, body) =>
      describeAuthorizeRequest(
        runtime,
        userId,
        parseAuthorizeParams(body.query),
      ),
    "authorize/approve": (userId, body) =>
      approveAuthorization(runtime, userId, {
        params: parseAuthorizeParams(body.query),
        scopes: body.scopes,
        requireConfirmation: body.requireConfirmation,
      }),
    "authorize/deny": (_userId, body) =>
      denyAuthorization(runtime, {
        params: parseAuthorizeParams(body.query),
      }),
    "connections/list": async (userId) => ({
      connections: await listConnections(runtime, userId),
      scopes: listScopeOptions(runtime),
    }),
    "connections/update": (userId, body) =>
      updateConnection(runtime, userId, body),
    "connections/revoke": async (userId, body) => {
      await revokeConnection(runtime, userId, body);
      return {};
    },
    "actions/get": (userId, body) =>
      confirmations.getPendingAction(userId, body.actionId),
    "actions/approve": (userId, body) =>
      confirmations.approvePendingAction(userId, body.actionId),
    "actions/deny": (userId, body) =>
      confirmations.denyPendingAction(userId, body.actionId),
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
  schema: z.ZodType<EndpointBody<E>>,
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

function parseBody<Output>(schema: z.ZodType<Output>, body: unknown): Output {
  const result = schema.safeParse(body ?? {});
  if (!result.success) {
    throw new HttpError(400, "Invalid request body.");
  }
  return result.data;
}
