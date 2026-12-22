import cors from "cors";
import express, { type Router } from "express";
import { registerMcpRoute } from "./mcpRoute";
import { registerOAuthRoutes } from "./oauth/routes";
import type { McpRuntimeBase } from "./runtime";
import type { McpFetchHandler } from "./server";
import { DAY_MS, SECOND_MS } from "./time";

export function createMcpRouter(
  runtime: McpRuntimeBase,
  mcpEndpoint: McpFetchHandler,
): Router {
  const router = express.Router();
  const mcpCors = createMcpCorsMiddleware();

  registerMcpRoute(router, runtime, mcpEndpoint, mcpCors);
  registerOAuthRoutes(router, runtime, mcpCors);

  return router;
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
