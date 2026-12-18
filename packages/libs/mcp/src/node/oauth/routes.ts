import express, {
  type ErrorRequestHandler,
  type Request as ExpressRequest,
  type Response as ExpressResponse,
  type NextFunction,
  type RequestHandler,
  type Router,
} from "express";
import type { McpRuntimeBase } from "../runtime";
import { MINUTE_MS, SECOND_MS } from "../time";
import {
  getAuthorizationServerMetadata,
  getProtectedResourceMetadata,
} from "./metadata";
import { exchangeToken, revokeToken } from "./token";

export const OAUTH_PATHS = {
  token: "/mcp/oauth/token",
  revoke: "/mcp/oauth/revoke",
  protectedResource: "/.well-known/oauth-protected-resource",
  authorizationServer: "/.well-known/oauth-authorization-server",
} as const;

const METADATA_MAX_AGE_SECONDS = (5 * MINUTE_MS) / SECOND_MS;

export function registerOAuthRoutes(
  router: Router,
  runtime: McpRuntimeBase,
  mcpCors: RequestHandler,
): void {
  const mcpPath = runtime.urls.mcpPath;
  const protectedResourcePaths = [
    OAUTH_PATHS.protectedResource,
    `${OAUTH_PATHS.protectedResource}${mcpPath}`,
  ];

  const issuerPath = runtime.urls.issuer.pathname.replace(/\/$/, "");
  // Per OAuth RFC 8414, serve authorization server metadata at both root and issuer-path locations.
  const authorizationServerPaths = issuerPath
    ? [
        OAUTH_PATHS.authorizationServer,
        `${OAUTH_PATHS.authorizationServer}${issuerPath}`,
      ]
    : [OAUTH_PATHS.authorizationServer];

  registerMetadataRoute(router, protectedResourcePaths, mcpCors, () =>
    getProtectedResourceMetadata(runtime),
  );
  registerMetadataRoute(router, authorizationServerPaths, mcpCors, () =>
    getAuthorizationServerMetadata(runtime),
  );

  registerOAuthPostRoute(
    router,
    OAUTH_PATHS.token,
    mcpCors,
    handleOAuthBodyError,
    (req, res) => handleTokenPost(runtime, req, res),
  );
  registerOAuthPostRoute(
    router,
    OAUTH_PATHS.revoke,
    mcpCors,
    handleRevokeBodyError,
    (req, res) => handleRevokePost(runtime, req, res),
  );
}

function registerMetadataRoute(
  router: Router,
  paths: string[],
  mcpCors: RequestHandler,
  getMetadata: () => Record<string, unknown>,
): void {
  for (const path of paths) {
    router.options(path, mcpCors);
    router.get(path, mcpCors, (_req, res) => {
      res
        .set("Cache-Control", `public, max-age=${METADATA_MAX_AGE_SECONDS}`)
        .json(getMetadata());
    });
  }
}

function registerOAuthPostRoute(
  router: Router,
  path: string,
  mcpCors: RequestHandler,
  bodyErrorHandler: ErrorRequestHandler,
  handler: (req: ExpressRequest, res: ExpressResponse) => Promise<void>,
): void {
  const oauthBodyParsers = [
    express.json({ limit: "64kb" }),
    express.urlencoded({ extended: false, limit: "64kb" }),
  ];

  router.options(path, mcpCors);
  router.post(
    path,
    mcpCors,
    ...oauthBodyParsers,
    bodyErrorHandler,
    (req: ExpressRequest, res: ExpressResponse) => handler(req, res),
  );
  router.all(path, mcpCors, respondMethodNotAllowed);
}

function respondMethodNotAllowed(
  _req: ExpressRequest,
  res: ExpressResponse,
): void {
  res
    .status(405)
    .set("Allow", "POST")
    .json({ error: "invalid_request", error_description: "Use POST." });
}

async function handleTokenPost(
  runtime: McpRuntimeBase,
  req: ExpressRequest,
  res: ExpressResponse,
): Promise<void> {
  try {
    const result = await exchangeToken(runtime, req.body);
    res
      .status(result.status)
      .set("Cache-Control", "no-store")
      .set("Pragma", "no-cache")
      .json(result.body);
  } catch (e) {
    console.error("[wasp:mcp]", e);
    res.status(500).json({
      error: "server_error",
      error_description: "Something went wrong.",
    });
  }
}

async function handleRevokePost(
  runtime: McpRuntimeBase,
  req: ExpressRequest,
  res: ExpressResponse,
): Promise<void> {
  try {
    await revokeToken(runtime, req.body);
  } catch (e) {
    console.error("[wasp:mcp]", e);
  }
  // Per OAuth RFC 7009, always respond 200 OK even for unknown or invalid tokens.
  res.status(200).end();
}

const handleOAuthBodyError: ErrorRequestHandler = (
  error: unknown,
  _req: ExpressRequest,
  res: ExpressResponse,
  next: NextFunction,
) => {
  if (isPayloadTooLargeError(error)) {
    res.status(413).json({
      error: "invalid_request",
      error_description: "The request body is too large.",
    });
    return;
  }
  if (error instanceof SyntaxError) {
    res.status(400).json({
      error: "invalid_request",
      error_description: "Invalid JSON body.",
    });
    return;
  }
  next(error);
};

const handleRevokeBodyError: ErrorRequestHandler = (
  error: unknown,
  _req: ExpressRequest,
  res: ExpressResponse,
  next: NextFunction,
) => {
  if (isPayloadTooLargeError(error) || error instanceof SyntaxError) {
    res.status(200).end();
    return;
  }
  next(error);
};

function isPayloadTooLargeError(error: unknown): boolean {
  return (
    typeof error === "object" &&
    error !== null &&
    "type" in error &&
    error.type === "entity.too.large"
  );
}
