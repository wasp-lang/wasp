import type { AuthInfo } from "@modelcontextprotocol/server";
import cors from "cors";
import express, {
  type ErrorRequestHandler,
  type Request as ExpressRequest,
  type Response as ExpressResponse,
  type NextFunction,
  type Router,
} from "express";
import { toNodeHandler } from "srvx/node";
import { getPrincipalFromBearerToken } from "./authenticate";
import {
  getAuthorizationServerMetadata,
  getProtectedResourceMetadata,
} from "./oauth/metadata";
import { exchangeToken, revokeToken, type OAuthParams } from "./oauth/token";
import { createRateLimiter, type RateLimiter } from "./rateLimit";
import { OAUTH_PATHS, type McpRuntimeBase } from "./runtime";
import { createAuthInfo } from "./server";
import { DAY_MS, SECOND_MS } from "./time";

type McpFetchHandler = {
  fetch: (
    request: Request,
    options?: { authInfo?: AuthInfo },
  ) => Promise<Response>;
};

export function createMcpRouter(
  runtime: McpRuntimeBase,
  mcpEndpoint: McpFetchHandler,
): Router {
  const router = express.Router();
  const requestLimiter =
    runtime.rateLimit === false ? null : createRateLimiter(runtime.rateLimit);
  const mcpCors = createMcpCorsMiddleware();
  const oauthBodyParsers = [
    express.json({ limit: "64kb" }),
    express.urlencoded({ extended: false, limit: "64kb" }),
  ];

  const mcpPath = runtime.urls.mcpPath;
  const protectedResourcePaths = [
    OAUTH_PATHS.protectedResource,
    `${OAUTH_PATHS.protectedResource}${mcpPath}`,
  ];
  // Per OAuth RFC 8414, serve authorization server metadata at both root and issuer-path locations.
  const issuerPath = new URL(runtime.urls.issuer).pathname.replace(/\/$/, "");
  const authorizationServerPaths = issuerPath
    ? [
        OAUTH_PATHS.authorizationServer,
        `${OAUTH_PATHS.authorizationServer}${issuerPath}`,
      ]
    : [OAUTH_PATHS.authorizationServer];

  router.all(mcpPath, mcpCors, (req, res, next) => {
    if (req.method === "OPTIONS") {
      res.status(204).end();
      return;
    }
    if (req.method !== "POST") {
      res
        .status(405)
        .set("Allow", "POST")
        .json(
          createJsonRpcErrorBody(
            "Method not allowed: this server is stateless, use POST.",
          ),
        );
      return;
    }
    handleMcpPost(runtime, mcpEndpoint, requestLimiter, req, res).catch(next);
  });

  for (const path of protectedResourcePaths) {
    router.options(path, mcpCors);
    router.get(path, mcpCors, (_req, res) => {
      res
        .set("Cache-Control", "public, max-age=300")
        .json(getProtectedResourceMetadata(runtime));
    });
  }

  for (const path of authorizationServerPaths) {
    router.options(path, mcpCors);
    router.get(path, mcpCors, (_req, res) => {
      res
        .set("Cache-Control", "public, max-age=300")
        .json(getAuthorizationServerMetadata(runtime));
    });
  }

  router.options(OAUTH_PATHS.token, mcpCors);
  router.post(
    OAUTH_PATHS.token,
    mcpCors,
    ...oauthBodyParsers,
    handleOAuthBodyError,
    (req: ExpressRequest, res: ExpressResponse) =>
      handleTokenPost(runtime, req, res),
  );
  router.all(OAUTH_PATHS.token, mcpCors, (_req, res) => {
    res
      .status(405)
      .set("Allow", "POST")
      .json({ error: "invalid_request", error_description: "Use POST." });
  });

  router.options(OAUTH_PATHS.revoke, mcpCors);
  router.post(
    OAUTH_PATHS.revoke,
    mcpCors,
    ...oauthBodyParsers,
    handleRevokeBodyError,
    (req: ExpressRequest, res: ExpressResponse) =>
      handleRevokePost(runtime, req, res),
  );
  router.all(OAUTH_PATHS.revoke, mcpCors, (_req, res) => {
    res
      .status(405)
      .set("Allow", "POST")
      .json({ error: "invalid_request", error_description: "Use POST." });
  });

  return router;
}

async function handleMcpPost(
  runtime: McpRuntimeBase,
  mcpEndpoint: McpFetchHandler,
  requestLimiter: RateLimiter | null,
  req: ExpressRequest,
  res: ExpressResponse,
): Promise<void> {
  const principal = await getPrincipalFromBearerToken(
    runtime,
    req.get("authorization"),
  );
  if (!principal) {
    // Per OAuth RFC 6750, omit the scope parameter when the app declares no initial scopes.
    const scopeParam =
      runtime.initialScopes.length > 0
        ? `, scope="${runtime.initialScopes.join(" ")}"`
        : "";
    res
      .status(401)
      .set(
        "WWW-Authenticate",
        `Bearer resource_metadata="${runtime.urls.protectedResourceMetadata}"${scopeParam}`,
      )
      .json(
        createJsonRpcErrorBody(
          "Authorization required. Connect with OAuth: see the WWW-Authenticate header.",
        ),
      );
    return;
  }

  if (requestLimiter) {
    const rateLimitResult = await requestLimiter.consume(
      principal.connectionId,
    );
    if (rateLimitResult.status === "limited") {
      res
        .status(429)
        .set("Retry-After", String(rateLimitResult.retryAfterSeconds))
        .json(
          createJsonRpcErrorBody(
            `Too many requests. Wait ${rateLimitResult.retryAfterSeconds} seconds before trying again.`,
          ),
        );
      return;
    }
  }

  const nodeHandler = toNodeHandler((request) =>
    mcpEndpoint.fetch(request, {
      authInfo: createAuthInfo(runtime, principal),
    }),
  );
  await nodeHandler(req, res);
}

async function handleTokenPost(
  runtime: McpRuntimeBase,
  req: ExpressRequest,
  res: ExpressResponse,
): Promise<void> {
  try {
    const result = await exchangeToken(runtime, extractOAuthParams(req.body));
    res
      .status(result.status)
      .set("Cache-Control", "no-store")
      .set("Pragma", "no-cache")
      .json(result.body);
  } catch (e) {
    console.error(e);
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
    const params = extractOAuthParams(req.body);
    await revokeToken(runtime, params.token);
  } catch (e) {
    console.error(e);
  }
  // Per OAuth RFC 7009, always respond 200 OK even for unknown or invalid tokens.
  res.status(200).end();
}

// Browser-based MCP clients call these routes from any origin using bearer tokens (never cookies).
function createMcpCorsMiddleware() {
  return cors({
    origin: "*",
    methods: ["GET", "POST", "DELETE", "OPTIONS"],
    allowedHeaders: [
      "Authorization",
      "Content-Type",
      "Accept",
      "Mcp-Protocol-Version",
      "Mcp-Session-Id",
      "Mcp-Method",
      "Mcp-Name",
      "Last-Event-ID",
    ],
    exposedHeaders: [
      "WWW-Authenticate",
      "Mcp-Protocol-Version",
      "Mcp-Session-Id",
      "Retry-After",
    ],
    maxAge: DAY_MS / SECOND_MS,
  });
}

function createJsonRpcErrorBody(message: string) {
  return {
    jsonrpc: "2.0",
    error: { code: -32000, message },
    id: null,
  };
}

function extractOAuthParams(body: unknown): OAuthParams {
  if (typeof body !== "object" || body === null || Array.isArray(body)) {
    return {};
  }
  const params: OAuthParams = {};
  for (const [key, value] of Object.entries(body)) {
    if (typeof value === "string") {
      params[key] = value;
    }
  }
  return params;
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
