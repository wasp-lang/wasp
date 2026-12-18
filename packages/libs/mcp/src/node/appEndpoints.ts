import { HttpError } from "@wasp/lib-sdk-core";
import express, {
  type Request as ExpressRequest,
  type Response as ExpressResponse,
  type Router,
} from "express";
import type { z } from "zod";
import type { McpAppEndpoint, McpAppEndpoints } from "../appEndpoints";
import {
  actionIdBodySchema,
  approveAuthorizationBodySchema,
  authorizeQueryBodySchema,
  emptyBodySchema,
  revokeConnectionBodySchema,
  updateConnectionBodySchema,
} from "./appEndpointSchemas";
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

export function createAppRouter(
  runtime: McpRuntimeBase,
  confirmations: ConfirmationAppActions,
  { getUserId }: CreateAppRouterOptions,
): Router {
  const router = express.Router();

  function createEndpointHandler<
    Endpoint extends McpAppEndpoint,
    ParsedBody = McpAppEndpoints[Endpoint]["body"],
  >(
    _endpoint: Endpoint,
    schema: z.ZodType<ParsedBody, McpAppEndpoints[Endpoint]["body"]>,
    handle: (
      userId: UserId,
      body: ParsedBody,
    ) => Promise<McpAppEndpoints[Endpoint]["result"]>,
  ) {
    return async (req: ExpressRequest, res: ExpressResponse) => {
      const userId = makeUserId(await getUserId(req));
      const body = parseBody(schema, req.body);
      res.json(await handle(userId, body));
    };
  }

  const handlers: Record<
    McpAppEndpoint,
    (req: ExpressRequest, res: ExpressResponse) => Promise<void>
  > = {
    "authorize/describe": createEndpointHandler(
      "authorize/describe",
      authorizeQueryBodySchema,
      (userId, body) =>
        describeAuthorizeRequest(
          runtime,
          userId,
          parseAuthorizeParams(body.query),
        ),
    ),
    "authorize/approve": createEndpointHandler(
      "authorize/approve",
      approveAuthorizationBodySchema,
      (userId, body) =>
        approveAuthorization(runtime, userId, {
          params: parseAuthorizeParams(body.query),
          scopes: body.scopes,
          requireConfirmation: body.requireConfirmation,
        }),
    ),
    "authorize/deny": createEndpointHandler(
      "authorize/deny",
      authorizeQueryBodySchema,
      (_userId, body) =>
        denyAuthorization(runtime, {
          params: parseAuthorizeParams(body.query),
        }),
    ),
    "connections/list": createEndpointHandler(
      "connections/list",
      emptyBodySchema,
      async (userId) => ({
        connections: await listConnections(runtime, userId),
        scopes: listScopeOptions(runtime),
      }),
    ),
    "connections/update": createEndpointHandler(
      "connections/update",
      updateConnectionBodySchema,
      (userId, body) => updateConnection(runtime, userId, body),
    ),
    "connections/revoke": createEndpointHandler(
      "connections/revoke",
      revokeConnectionBodySchema,
      async (userId, body) => {
        await revokeConnection(runtime, userId, body);
        return {};
      },
    ),
    "actions/get": createEndpointHandler(
      "actions/get",
      actionIdBodySchema,
      (userId, body) => confirmations.getPendingAction(userId, body.actionId),
    ),
    "actions/approve": createEndpointHandler(
      "actions/approve",
      actionIdBodySchema,
      (userId, body) =>
        confirmations.approvePendingAction(userId, body.actionId),
    ),
    "actions/deny": createEndpointHandler(
      "actions/deny",
      actionIdBodySchema,
      (userId, body) => confirmations.denyPendingAction(userId, body.actionId),
    ),
  };

  for (const [endpoint, handler] of Object.entries(handlers)) {
    router.post(`/${endpoint}`, handler);
  }

  return router;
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
