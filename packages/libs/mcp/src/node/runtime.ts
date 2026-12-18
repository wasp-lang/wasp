import { stripTrailingSlash } from "@wasp/lib-sdk-core";
import { z } from "zod";
import { expandScopes, type ScopeDefinitions } from "../scopes";
import type {
  AnyMcpTool,
  InsufficientScopeBehavior,
  McpServerConfig,
  McpServerTestHooks,
} from "./config";
import {
  createTokenCipher,
  deriveRequestStateKey,
  type TokenCipher,
} from "./crypto";
import type { ClientMetadata } from "./oauth/cimd";
import type { McpRateLimit } from "./rateLimit";
import type { ConnectionStore, PendingActionStore } from "./store";
import { DAY_MS } from "./time";
import { createTtlCache, type TtlCache } from "./ttlCache";

export const OAUTH_PATHS = {
  token: "/mcp/oauth/token",
  revoke: "/mcp/oauth/revoke",
  protectedResource: "/.well-known/oauth-protected-resource",
  authorizationServer: "/.well-known/oauth-authorization-server",
} as const;

export type McpRuntimeBase = {
  name: string;
  title?: string;
  allowLoopbackClients: boolean;
  scopes: ScopeDefinitions;
  initialScopes: string[];
  insufficientScope: InsufficientScopeBehavior;
  rateLimit: McpRateLimit | null;
  connections: ConnectionStore;
  pendingActions: PendingActionStore;
  cipher: TokenCipher;
  requestStateKey: string;
  clientMetadataCache: TtlCache<string, ClientMetadata>;
  now: () => Date;
  fetchClientMetadata?: (url: URL) => Promise<unknown>;
  confirmationPolling?: McpServerTestHooks["confirmation"];
  urls: {
    issuer: URL;
    frontendUrl: string;
    mcpPath: string;
    mcpResource: string;
    protectedResourceMetadata: string;
    authorizationEndpoint: string;
    tokenEndpoint: string;
    revocationEndpoint: string;
    confirmUrl: (actionId: string) => string;
  };
};

export type Runtime<User = unknown> = McpRuntimeBase & {
  config: McpServerConfig<User>;
  tools: Map<string, AnyMcpTool<User>>;
};

export function createRuntime<User>(
  config: McpServerConfig<User>,
  testHooks: McpServerTestHooks = {},
): Runtime<User> {
  const tools = new Map<string, AnyMcpTool<User>>();
  for (const tool of config.tools) {
    assertJsonSchemas(tool);
    tools.set(tool.name, tool);
  }

  const hasDestructiveTools = config.tools.some((tool) =>
    Boolean(tool.destructive),
  );
  if (hasDestructiveTools && !config.urls.confirmPath) {
    throw new Error(
      "MCP urls.confirmPath is required when any tool is destructive.",
    );
  }

  const serverUrl = stripTrailingSlash(config.urls.serverUrl);
  const issuer = new URL(serverUrl);
  const frontendUrl = stripTrailingSlash(config.urls.frontendUrl);
  const mcpPath = config.urls.mcpPath ?? "/mcp";
  const confirmPath = config.urls.confirmPath;
  const now = testHooks.now ?? (() => new Date());

  return {
    name: config.name,
    title: config.title,
    allowLoopbackClients: config.allowLoopbackClients ?? false,
    scopes: config.scopes,
    initialScopes: expandScopes(
      config.scopes,
      config.initialScopes ?? Object.keys(config.scopes),
    ),
    insufficientScope: config.insufficientScope ?? "stepUp",
    rateLimit: config.rateLimit === false ? null : (config.rateLimit ?? {}),
    config,
    connections: config.store.connections,
    pendingActions: config.store.pendingActions,
    cipher: createTokenCipher(config.secret),
    requestStateKey: deriveRequestStateKey(config.secret),
    clientMetadataCache: createTtlCache({
      ttlMs: DAY_MS,
      maxEntries: 1000,
      now,
    }),
    tools,
    now,
    fetchClientMetadata: testHooks.fetchClientMetadata,
    confirmationPolling: testHooks.confirmation,
    urls: {
      issuer,
      frontendUrl,
      mcpPath,
      mcpResource: `${serverUrl}${mcpPath}`,
      protectedResourceMetadata: `${serverUrl}${OAUTH_PATHS.protectedResource}${mcpPath}`,
      authorizationEndpoint: `${frontendUrl}${config.urls.consentPath}`,
      tokenEndpoint: `${serverUrl}${OAUTH_PATHS.token}`,
      revocationEndpoint: `${serverUrl}${OAUTH_PATHS.revoke}`,
      confirmUrl: (actionId: string) => {
        if (!confirmPath) {
          throw new Error("MCP urls.confirmPath is not configured.");
        }
        return `${frontendUrl}${confirmPath(actionId)}`;
      },
    },
  };
}

function assertJsonSchemas<User>(tool: AnyMcpTool<User>): void {
  // Check the Zod definition tag instead of instanceof so differing Zod copies still validate.
  if (tool.input._zod.def.type !== "object") {
    throw new Error(
      `MCP tool "${tool.name}": input must be a z.object(), since MCP arguments are always an object.`,
    );
  }
  const schemas = [
    ["input", tool.input],
    ["output", tool.output],
  ] as const;
  for (const [io, schema] of schemas) {
    if (!schema) {
      continue;
    }
    try {
      z.toJSONSchema(schema, { io });
    } catch (e) {
      const reason = e instanceof Error ? e.message : String(e);
      throw new Error(
        `MCP tool "${tool.name}": its ${io} schema can't be sent as JSON (${reason}). Use JSON types, e.g. z.iso.datetime() instead of z.date().`,
      );
    }
  }
}
