import {
  Client,
  StreamableHTTPClientTransport,
  type ClientCapabilities,
  type ElicitRequest,
  type ElicitResult,
} from "@modelcontextprotocol/client";
import { HttpError } from "@wasp/lib-sdk-core";
import express, {
  type ErrorRequestHandler,
  type Express,
  type Request as ExpressRequest,
  type Response as ExpressResponse,
  type NextFunction,
} from "express";
import { randomBytes } from "node:crypto";
import type { Server } from "node:http";
import type { AddressInfo } from "node:net";
import { z } from "zod";
import type { McpAppCall } from "../src/appEndpoints";
import {
  createWaspMcp,
  defineMcpTool,
  McpToolError,
  type McpServerConfig,
} from "../src/node";
import type { McpServerTestHooks } from "../src/node/config";
import { createPkceChallenge } from "../src/node/crypto";
import { createMemoryStore } from "./memoryStore";

export const FRONTEND_URL = "http://localhost:3000";
export const CLIENT_ID = "https://client.example/oauth/metadata.json";
export const REDIRECT_URI = "http://127.0.0.1:9999/callback";

type TestUser = { id: string; username: string };
type TestNote = { id: string; userId: string; text: string };
type AuthorizeOptions = {
  scopes?: string[];
  requested?: string[];
  requireConfirmation?: boolean;
};
type ConnectOptions = {
  capabilities?: ClientCapabilities;
  onElicit?: (
    params: ElicitRequest["params"],
  ) => ElicitResult | Promise<ElicitResult>;
  era?: "modern" | "legacy";
};

export async function createTestApp(
  overrides: Partial<McpServerConfig<TestUser>> = {},
  testHooks: McpServerTestHooks = {},
) {
  const store = createMemoryStore();
  const users = new Map<string, TestUser>([
    ["u1", { id: "u1", username: "alice" }],
    ["u2", { id: "u2", username: "bob" }],
  ]);
  const notes: TestNote[] = [];
  const defaultTools = createDefaultTools(notes);

  const { expressApp, server, listenUrl } = await startExpressServer();
  const serverUrl = overrides.urls?.serverUrl ?? listenUrl;

  const config: McpServerConfig<TestUser> = {
    name: "notes",
    title: "Notes",
    instructions: "Notes keeps short notes. Use list_notes first.",
    scopes: {
      "notes:read": { label: "View your notes" },
      "notes:write": {
        label: "Create and delete notes",
        implies: ["notes:read"],
      },
    },
    tools: defaultTools,
    urls: createTestUrls(serverUrl),
    store,
    getUser: async (id) => users.get(id) ?? null,
    describeUser: (user) => ({ id: user.id, username: user.username }),
    secret: "test-secret-that-is-at-least-32-bytes-long",
    ...overrides,
  };

  const resolvedTestHooks: McpServerTestHooks = {
    fetchClientMetadata: async (url) => ({
      client_id: url.toString(),
      client_name: "Test Client",
      redirect_uris: [REDIRECT_URI],
    }),
    confirmation: { waitMs: 300, pollMs: 10, maxWaits: 3 },
    ...testHooks,
  };

  const mcp = await createMcpOrCloseServer(server, config, resolvedTestHooks);
  mountTestRoutes(expressApp, mcp);

  const openClients: { close: () => Promise<void> }[] = [];

  const send = (path: string, init?: RequestInit) =>
    fetch(`${listenUrl}${path}`, init);

  const rawAppCall = (userId: string, endpoint: string, body: unknown) =>
    send(`/mcp-app/${endpoint}`, {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
        "x-test-user-id": userId,
      },
      body: JSON.stringify(body),
    });

  const callAs = (userId: string): McpAppCall =>
    (async (endpoint, body) => {
      const response = await rawAppCall(userId, endpoint, body);
      const data = await response.json();
      if (!response.ok) {
        throw new HttpError(
          response.status,
          (data as { message?: string }).message ?? "Request failed",
        );
      }
      return data;
    }) as McpAppCall;

  const listConnections = async (userId: string) =>
    (await callAs(userId)("connections/list", {})).connections;

  async function approve(userId: string, options: AuthorizeOptions = {}) {
    const verifier = randomBytes(32).toString("base64url");
    const params = {
      response_type: "code",
      client_id: CLIENT_ID,
      redirect_uri: REDIRECT_URI,
      code_challenge: createPkceChallenge(verifier),
      code_challenge_method: "S256",
      state: "xyz",
      scope: (options.requested ?? options.scopes ?? ["notes:write"]).join(" "),
      resource: `${serverUrl}/mcp`,
    };
    const { redirectTo } = await callAs(userId)("authorize/approve", {
      query: toQueryString(params),
      scopes: options.scopes ?? ["notes:write"],
      requireConfirmation: options.requireConfirmation ?? true,
    });
    const code = new URL(redirectTo).searchParams.get("code")!;
    return { code, verifier, redirectTo };
  }

  async function authorize(userId: string, options: AuthorizeOptions = {}) {
    const { code, verifier, redirectTo } = await approve(userId, options);
    const response = await send(
      "/mcp/oauth/token",
      createTokenRequest({
        grant_type: "authorization_code",
        code,
        redirect_uri: REDIRECT_URI,
        client_id: CLIENT_ID,
        code_verifier: verifier,
      }),
    );
    const tokens = (await response.json()) as {
      access_token: string;
      refresh_token: string;
      scope: string;
    };
    return { ...tokens, code, verifier, redirectTo };
  }

  async function connect(accessToken: string, options: ConnectOptions = {}) {
    const transport = new StreamableHTTPClientTransport(
      new URL(`${listenUrl}/mcp`),
      {
        requestInit: {
          headers: { Authorization: `Bearer ${accessToken}` },
        },
      },
    );
    const client = new Client(
      { name: "test", version: "1.0.0" },
      {
        capabilities: options.capabilities ?? {},
        versionNegotiation: {
          mode: options.era === "legacy" ? "legacy" : "auto",
        },
      },
    );
    if (options.onElicit && options.capabilities?.elicitation) {
      client.setRequestHandler("elicitation/create", (request) =>
        options.onElicit!(request.params),
      );
    }
    await client.connect(transport);
    const handle = {
      client,
      callTool: (name: string, args: Record<string, unknown> = {}) =>
        client.callTool({ name, arguments: args }),
      toolNames: async () =>
        (await client.listTools()).tools.map((tool) => tool.name).sort(),
      close: () => client.close(),
    };
    openClients.push(handle);
    return handle;
  }

  async function connectAs(
    userId: string,
    options: ConnectOptions & AuthorizeOptions = {},
  ) {
    const { access_token } = await authorize(userId, options);
    const connection = await connect(access_token, options);
    return { ...connection, accessToken: access_token };
  }

  const rawCall = (
    accessToken: string | null,
    name: string,
    args: Record<string, unknown> = {},
  ) =>
    send("/mcp", {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
        Accept: "application/json, text/event-stream",
        "Mcp-Protocol-Version": "2025-11-25",
        ...(accessToken && { Authorization: `Bearer ${accessToken}` }),
      },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 1,
        method: "tools/call",
        params: { name, arguments: args },
      }),
    });

  async function close() {
    for (const handle of openClients) {
      await handle.close();
    }
    openClients.length = 0;
    await closeHttpServer(server);
  }

  return {
    mcp,
    serverUrl,
    store,
    notes,
    users,
    send,
    rawAppCall,
    callAs,
    listConnections,
    approve,
    authorize,
    connect,
    connectAs,
    rawCall,
    close,
  };
}

export type TestApp = Awaited<ReturnType<typeof createTestApp>>;

export async function withTestApp<Result>(
  run: (app: TestApp) => Promise<Result>,
  overrides: Partial<McpServerConfig<TestUser>> = {},
  testHooks: McpServerTestHooks = {},
): Promise<Result> {
  const app = await createTestApp(overrides, testHooks);
  try {
    return await run(app);
  } finally {
    await app.close();
  }
}

export function createTestUrls(serverUrl: string) {
  return {
    serverUrl,
    frontendUrl: FRONTEND_URL,
    consentPath: "/mcp/connect",
    confirmPath: (actionId: string) => `/mcp/confirm?action=${actionId}`,
  };
}

export function createTokenRequest(
  params: Record<string, string>,
): RequestInit {
  return {
    method: "POST",
    headers: { "Content-Type": "application/x-www-form-urlencoded" },
    body: new URLSearchParams(params),
  };
}

export function createTestClock(initialTime: string | Date) {
  let currentTime = new Date(initialTime);
  return {
    now: () => currentTime,
    advanceTo: (nextTime: string | Date) => {
      currentTime = new Date(nextTime);
    },
  };
}

export function toQueryString(params: Record<string, string>): string {
  return `?${new URLSearchParams(params)}`;
}

export function closeHttpServer(server: Server): Promise<void> {
  return new Promise((resolve, reject) => {
    server.close((error) => {
      if (error) {
        reject(error);
      } else {
        resolve();
      }
    });
  });
}

function createDefaultTools(notes: TestNote[]) {
  let nextNoteId = 1;

  return [
    defineMcpTool({
      name: "list_notes",
      title: "List notes",
      description: "Lists the user's notes.",
      input: z.object({}),
      output: z.object({
        notes: z.array(z.object({ id: z.string(), text: z.string() })),
      }),
      scope: "notes:read",
      readOnly: true,
      operation: async (_args, context: { user: TestUser }) => ({
        notes: notes
          .filter((note) => note.userId === context.user.id)
          .map(({ id, text }) => ({ id, text })),
      }),
    }),
    defineMcpTool({
      name: "create_note",
      title: "Create a note",
      description: "Creates a note.",
      input: z.object({ text: z.string().min(1).max(200) }),
      output: z.object({ id: z.string(), text: z.string() }),
      scope: "notes:write",
      operation: async (
        { text }: { text: string },
        context: { user: TestUser },
      ) => {
        const note = {
          id: String(nextNoteId++),
          userId: context.user.id,
          text,
        };
        notes.push(note);
        return {
          id: note.id,
          text: note.text,
          extra: "not in the output schema",
        };
      },
    }),
    defineMcpTool({
      name: "delete_note",
      title: "Delete a note",
      description: "Deletes a note.",
      input: z.object({ id: z.string() }),
      output: z.object({ id: z.string() }),
      scope: "notes:write",
      destructive: {
        describe: ({ id }) => ({
          title: `Delete note ${id}`,
          details: notes.find((note) => note.id === id)?.text,
        }),
      },
      operation: async (
        { id }: { id: string },
        context: { user: TestUser },
      ) => {
        const index = notes.findIndex(
          (note) => note.id === id && note.userId === context.user.id,
        );
        if (index === -1) {
          throw new HttpError(404, `Note ${id} not found.`, {
            data: { nextStep: "Use list_notes to find valid IDs." },
          });
        }
        notes.splice(index, 1);
        return { id };
      },
    }),
    defineMcpTool({
      name: "explode",
      description: "Always fails.",
      input: z.object({ kind: z.enum(["tool", "internal"]) }),
      operation: async ({ kind }: { kind: "tool" | "internal" }) => {
        if (kind === "tool") {
          throw new McpToolError(
            "conflict",
            "Already exploded.",
            "Try something else.",
          );
        }
        throw new Error("database password is hunter2");
      },
    }),
  ];
}

async function startExpressServer() {
  const expressApp = express();
  const server = await new Promise<Server>((resolve) => {
    const httpServer = expressApp.listen(0, "127.0.0.1", () =>
      resolve(httpServer),
    );
  });
  const listenUrl = `http://127.0.0.1:${(server.address() as AddressInfo).port}`;
  return { expressApp, server, listenUrl };
}

async function createMcpOrCloseServer(
  server: Server,
  config: McpServerConfig<TestUser>,
  testHooks: McpServerTestHooks,
) {
  try {
    return createWaspMcp(config, testHooks);
  } catch (e) {
    await closeHttpServer(server);
    throw e;
  }
}

function mountTestRoutes(
  expressApp: Express,
  mcp: ReturnType<typeof createWaspMcp<TestUser>>,
): void {
  expressApp.use(mcp.router);
  expressApp.use(
    "/mcp-app",
    express.json(),
    mcp.createAppRouter({
      getUserId: (req) => {
        const userId = req.get("x-test-user-id");
        if (!userId) {
          throw new HttpError(401);
        }
        return userId;
      },
    }),
  );
  expressApp.get("/app-route", (_req, res) => {
    res.json({ fromApp: true });
  });
  const errorHandler: ErrorRequestHandler = (
    error: unknown,
    _req: ExpressRequest,
    res: ExpressResponse,
    _next: NextFunction,
  ) => {
    if (error instanceof HttpError) {
      res.status(error.statusCode).json({ message: error.message });
      return;
    }
    res.status(500).json({ message: "Internal error" });
  };
  expressApp.use(errorHandler);
}
