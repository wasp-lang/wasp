import { stripTrailingSlash } from "@wasp/lib-sdk-core";
import { z } from "zod";
import { expandScopes, type ScopeDefinitions } from "../scopes";
import type {
  AnyMcpTool,
  InsufficientScopeBehavior,
  McpServerConfig,
  McpServerTestHooks,
} from "./config";
import { deriveRequestStateKey } from "./crypto";
import type { ClientMetadata } from "./oauth/cimd";
import { OAUTH_PATHS } from "./oauth/routes";
import { createTokenCipher, type TokenCipher } from "./oauth/tokenCipher";
import type { McpRateLimit } from "./rateLimit";
import type { ConnectionStore, PendingActionStore } from "./store";
import { DAY_MS } from "./time";
import { createTtlCache, type TtlCache } from "./ttlCache";

export type McpRuntimeBase = {
  appLabel: string;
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
  fetchClientMetadata?: McpServerTestHooks["fetchClientMetadata"];
  confirmationPolling?: McpServerTestHooks["confirmation"];
  urls: {
    issuer: URL;
    issuerUrl: string;
    frontendUrl: string;
    mcpPath: string;
    tokenPath: string;
    revokePath: string;
    mcpResource: string;
    protectedResourceMetadata: string;
    authorizationEndpoint: string;
    tokenEndpoint: string;
    revocationEndpoint: string;
    confirmUrl: (actionId: string) => string;
  };
};

export type McpRuntime<User = unknown> = McpRuntimeBase & {
  config: McpServerConfig<User>;
  tools: Map<string, AnyMcpTool<User>>;
};

export function createMcpRuntime<User>(
  config: McpServerConfig<User>,
  testHooks: McpServerTestHooks = {},
): McpRuntime<User> {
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
  const tokenPath = `${mcpPath}/oauth/token`;
  const revokePath = `${mcpPath}/oauth/revoke`;
  const now = testHooks.now ?? (() => new Date());

  return {
    appLabel: config.title ?? config.name,
    allowLoopbackClients: config.allowLoopbackClients ?? false,
    scopes: config.scopes,
    initialScopes: expandScopes(
      config.scopes,
      config.initialScopes ?? Object.keys(config.scopes),
    ),
    insufficientScope: config.insufficientScope ?? "stepUp",
    rateLimit: normalizeRateLimit(config.rateLimit),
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
      issuerUrl: serverUrl,
      frontendUrl,
      mcpPath,
      tokenPath,
      revokePath,
      mcpResource: `${serverUrl}${mcpPath}`,
      protectedResourceMetadata: `${serverUrl}${OAUTH_PATHS.protectedResource}${mcpPath}`,
      authorizationEndpoint: `${frontendUrl}${config.urls.consentPath}`,
      tokenEndpoint: `${serverUrl}${tokenPath}`,
      revocationEndpoint: `${serverUrl}${revokePath}`,
      confirmUrl: (actionId: string) => {
        if (!confirmPath) {
          throw new Error("MCP urls.confirmPath is not configured.");
        }
        return `${frontendUrl}${confirmPath(actionId)}`;
      },
    },
  };
}

function normalizeRateLimit(
  rateLimit: McpRateLimit | false | undefined,
): McpRateLimit | null {
  return rateLimit === false ? null : (rateLimit ?? {});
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
