import { HttpError } from "@wasp/lib-sdk-core";
import express, { type Request as ExpressRequest, type Router } from "express";
import type { z } from "zod";
import type { AuthorizeParams } from "../types";
import {
  actionIdBodySchema,
  approveAuthorizationBodySchema,
  authorizeQueryBodySchema,
  revokeConnectionBodySchema,
  updateConnectionBodySchema,
} from "./appEndpointSchemas";
import type { ConfirmationAppActions } from "./confirmations";
import { asActionId, asClientId, asUserId } from "./ids";
import {
  approveAuthorization,
  denyAuthorization,
  describeAuthorizeRequest,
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

export function createAppRouter(
  runtime: McpRuntimeBase,
  confirmations: ConfirmationAppActions,
  { getUserId }: CreateAppRouterOptions,
): Router {
  const router = express.Router();

  router.post("/authorize/describe", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    const body = parseBody(authorizeQueryBodySchema, req.body);
    res.json(
      await describeAuthorizeRequest(
        runtime,
        userId,
        parseAuthorizeParams(body.query),
      ),
    );
  });

  router.post("/authorize/approve", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    const body = parseBody(approveAuthorizationBodySchema, req.body);
    res.json(
      await approveAuthorization(runtime, userId, {
        params: parseAuthorizeParams(body.query),
        scopes: body.scopes,
        requireConfirmation: body.requireConfirmation,
      }),
    );
  });

  router.post("/authorize/deny", async (req, res) => {
    await getUserId(req);
    const body = parseBody(authorizeQueryBodySchema, req.body);
    res.json(
      await denyAuthorization(runtime, {
        params: parseAuthorizeParams(body.query),
      }),
    );
  });

  router.post("/connections/list", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    res.json({
      connections: await listConnections(runtime, userId),
      scopes: listScopeOptions(runtime),
    });
  });

  router.post("/connections/update", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    const body = parseBody(updateConnectionBodySchema, req.body);
    res.json(
      await updateConnection(runtime, userId, {
        ...body,
        clientId: asClientId(body.clientId),
      }),
    );
  });

  router.post("/connections/revoke", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    const body = parseBody(revokeConnectionBodySchema, req.body);
    await revokeConnection(runtime, userId, {
      clientId: asClientId(body.clientId),
    });
    res.json({});
  });

  router.post("/actions/get", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    const body = parseBody(actionIdBodySchema, req.body);
    res.json(
      await confirmations.getPendingAction(userId, asActionId(body.actionId)),
    );
  });

  router.post("/actions/approve", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    const body = parseBody(actionIdBodySchema, req.body);
    res.json(
      await confirmations.approvePendingAction(
        userId,
        asActionId(body.actionId),
      ),
    );
  });

  router.post("/actions/deny", async (req, res) => {
    const userId = asUserId(await getUserId(req));
    const body = parseBody(actionIdBodySchema, req.body);
    res.json(
      await confirmations.denyPendingAction(userId, asActionId(body.actionId)),
    );
  });

  return router;
}

const AUTHORIZE_PARAM_KEYS = [
  "response_type",
  "client_id",
  "redirect_uri",
  "code_challenge",
  "code_challenge_method",
  "state",
  "scope",
  "resource",
] as const satisfies readonly (keyof AuthorizeParams)[];

function parseAuthorizeParams(search: string): AuthorizeParams {
  const searchParams = new URLSearchParams(search);
  const params: AuthorizeParams = {};
  for (const key of AUTHORIZE_PARAM_KEYS) {
    const value = searchParams.get(key);
    if (value !== null) {
      params[key] = value;
    }
  }
  return params;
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
