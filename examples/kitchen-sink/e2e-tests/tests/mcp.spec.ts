import {
  Client,
  StreamableHTTPClientTransport,
} from "@modelcontextprotocol/client";
import { expect, test } from "@playwright/test";
import { createHash, randomBytes } from "node:crypto";
import { createServer, type Server } from "node:http";
import type { AddressInfo } from "node:net";
import { WASP_SERVER_URL } from "../playwright.config";
import { performLogin, setupTestUser } from "./auth";
import { isRunningInDevMode } from "./helpers";

const MCP_URL = `${WASP_SERVER_URL}/mcp`;

test.describe("mcp", () => {
  // Wasp only accepts http://localhost client IDs in development.
  test.skip(!isRunningInDevMode(), "Loopback MCP clients are dev-only");

  const credentials = setupTestUser();
  let clientHost: ClientHost;

  test.beforeAll(async () => {
    clientHost = await startClientHost();
  });

  test.afterAll(async () => {
    clientHost.server.close();
  });

  test("an MCP client connects as the user and calls tools", async ({
    page,
  }) => {
    const unauthenticated = await fetch(MCP_URL, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: "{}",
    });
    expect(unauthenticated.status).toBe(401);
    const challenge = unauthenticated.headers.get("www-authenticate") ?? "";
    const resourceMetadataUrl = challenge.match(
      /resource_metadata="([^"]+)"/,
    )![1]!;

    const resourceMetadata = await (await fetch(resourceMetadataUrl)).json();
    const authServerMetadata = await (
      await fetch(
        `${resourceMetadata.authorization_servers[0]}/.well-known/oauth-authorization-server`,
      )
    ).json();

    const verifier = randomBytes(32).toString("base64url");
    const state = randomBytes(8).toString("hex");
    const authorizeUrl = new URL(authServerMetadata.authorization_endpoint);
    authorizeUrl.search = new URLSearchParams({
      response_type: "code",
      client_id: clientHost.clientId,
      redirect_uri: clientHost.redirectUri,
      code_challenge: createHash("sha256").update(verifier).digest("base64url"),
      code_challenge_method: "S256",
      state,
      resource: MCP_URL,
    }).toString();

    await performLogin(page, credentials);
    await expect(page).toHaveURL("/");
    await page.goto(authorizeUrl.toString());
    await page.getByRole("button", { name: "Allow" }).click();
    await page.waitForURL(`${clientHost.redirectUri}**`);

    const redirect = new URL(page.url());
    expect(redirect.searchParams.get("state")).toBe(state);

    const tokenResponse = await fetch(authServerMetadata.token_endpoint, {
      method: "POST",
      headers: { "content-type": "application/x-www-form-urlencoded" },
      body: new URLSearchParams({
        grant_type: "authorization_code",
        code: redirect.searchParams.get("code")!,
        redirect_uri: clientHost.redirectUri,
        client_id: clientHost.clientId,
        code_verifier: verifier,
        resource: MCP_URL,
      }),
    });
    expect(tokenResponse.status).toBe(200);
    const { access_token } = await tokenResponse.json();

    const description = `MCP task ${randomBytes(4).toString("hex")}`;
    const client = await connectMcpClient(access_token);
    try {
      const { tools } = await client.listTools();
      expect(tools.map((tool) => tool.name)).toEqual(
        expect.arrayContaining(["get_tasks", "create_task", "whoami"]),
      );

      const created = await client.callTool({
        name: "create_task",
        arguments: { description },
      });
      expect(created.isError).toBeFalsy();

      const listed = await client.callTool({
        name: "get_tasks",
        arguments: {},
      });
      expect(JSON.stringify(listed.content)).toContain(description);
    } finally {
      await client.close();
    }

    await page.goto("/tasks");
    await expect(page.getByText(description)).toBeVisible();
  });
});

type ClientHost = {
  server: Server;
  clientId: string;
  redirectUri: string;
};

// Hosts the client's metadata document (CIMD) and its redirect URI, the way
// a real MCP client does on its own domain.
async function startClientHost(): Promise<ClientHost> {
  let base = "";
  const server = createServer((req, res) => {
    if (req.url === "/client.json") {
      res.setHeader("content-type", "application/json");
      res.end(
        JSON.stringify({
          client_id: `${base}/client.json`,
          client_name: "Kitchen Sink E2E",
          redirect_uris: [`${base}/callback`],
          grant_types: ["authorization_code", "refresh_token"],
          response_types: ["code"],
          token_endpoint_auth_method: "none",
        }),
      );
      return;
    }
    res.end("ok");
  });
  await new Promise<void>((resolve) => server.listen(0, "localhost", resolve));
  base = `http://localhost:${(server.address() as AddressInfo).port}`;
  return {
    server,
    clientId: `${base}/client.json`,
    redirectUri: `${base}/callback`,
  };
}

async function connectMcpClient(accessToken: string): Promise<Client> {
  const transport = new StreamableHTTPClientTransport(new URL(MCP_URL), {
    requestInit: { headers: { Authorization: `Bearer ${accessToken}` } },
  });
  const client = new Client({ name: "kitchen-sink-e2e", version: "1.0.0" });
  await client.connect(transport);
  return client;
}
