import type {
  Request as ExpressRequest,
  Response as ExpressResponse,
  RequestHandler,
  Router,
} from "express";
import { toNodeHandler } from "srvx/node";
import { createAuthInfo, getPrincipalFromBearerToken } from "./authenticate";
import type { McpRuntimeBase } from "./runtime";
import type { McpFetchHandler } from "./server";

export function registerMcpRoute(
  router: Router,
  runtime: McpRuntimeBase,
  mcpEndpoint: McpFetchHandler,
  mcpCors: RequestHandler,
): void {
  router.all(runtime.urls.mcpPath, mcpCors, (req, res, next) => {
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
    handleMcpPost(runtime, mcpEndpoint, req, res).catch(next);
  });
}

async function handleMcpPost(
  runtime: McpRuntimeBase,
  mcpEndpoint: McpFetchHandler,
  req: ExpressRequest,
  res: ExpressResponse,
): Promise<void> {
  const principal = await getPrincipalFromBearerToken(
    runtime,
    req.get("authorization"),
  );
  if (!principal) {
    res
      .status(401)
      .set("WWW-Authenticate", createWwwAuthenticateHeader(runtime))
      .json(
        createJsonRpcErrorBody(
          "Authorization required. Connect with OAuth: see the WWW-Authenticate header.",
        ),
      );
    return;
  }

  const nodeHandler = toNodeHandler((request) =>
    mcpEndpoint.fetch(request, { authInfo: createAuthInfo(principal) }),
  );
  await nodeHandler(req, res);
}

function createWwwAuthenticateHeader(runtime: McpRuntimeBase): string {
  return `Bearer resource_metadata="${runtime.urls.protectedResourceMetadata}"`;
}

function createJsonRpcErrorBody(message: string) {
  return {
    jsonrpc: "2.0",
    error: { code: -32000, message },
    id: null,
  };
}
