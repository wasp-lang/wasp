import { describe, expect, it } from "vitest";
import {
  CLIENT_ID,
  FRONTEND_URL,
  REDIRECT_URI,
  toQueryString,
  withTestApp,
} from "./helpers";
import { createMemoryStore } from "./memoryStore";

describe("discovery", () => {
  it("answers an unauthenticated MCP request with 401 pointing at the metadata", async () => {
    await withTestApp(
      async (app) => {
        const response = await app.rawCall(null, "list_notes");
        expect(response.status).toBe(401);
        expect(response.headers.get("WWW-Authenticate")).toBe(
          `Bearer resource_metadata="${app.serverUrl}/.well-known/oauth-protected-resource/mcp", scope="notes:read"`,
        );
      },
      { initialScopes: ["notes:read"] },
    );
  });

  it("serves protected-resource and authorization-server metadata", async () => {
    await withTestApp(
      async (app) => {
        const resource = await (
          await app.send("/.well-known/oauth-protected-resource/mcp")
        ).json();
        expect(resource).toMatchObject({
          resource: `${app.serverUrl}/mcp`,
          authorization_servers: [app.serverUrl],
          scopes_supported: ["notes:read"],
        });

        const serverMetadata = await (
          await app.send("/.well-known/oauth-authorization-server")
        ).json();
        expect(serverMetadata).toMatchObject({
          issuer: app.serverUrl,
          authorization_endpoint: `${FRONTEND_URL}/mcp/connect`,
          token_endpoint: `${app.serverUrl}/mcp/oauth/token`,
          code_challenge_methods_supported: ["S256"],
          client_id_metadata_document_supported: true,
          scopes_supported: ["notes:read", "notes:write"],
        });
      },
      { initialScopes: ["notes:read"] },
    );
  });

  it("answers CORS preflights and leaves other paths to the app", async () => {
    await withTestApp(async (app) => {
      const preflight = await app.send("/mcp", { method: "OPTIONS" });
      expect(preflight.status).toBe(204);
      expect(preflight.headers.get("Access-Control-Allow-Origin")).toBe("*");

      const appResponse = await app.send("/app-route");
      expect(appResponse.status).toBe(200);
      expect(await appResponse.json()).toEqual({ fromApp: true });
    });
  });
});

describe("consent", () => {
  const baseParams = {
    response_type: "code",
    client_id: CLIENT_ID,
    redirect_uri: REDIRECT_URI,
    code_challenge: "a".repeat(43),
    code_challenge_method: "S256",
    state: "xyz",
    scope: "notes:read",
  };

  it("describes the request with the client's verified domain and every scope", async () => {
    await withTestApp(async (app) => {
      const result = await app.callAs("u1")("authorize/describe", {
        query: toQueryString(baseParams),
      });
      expect(result).toMatchObject({
        ok: true,
        clientName: "Test Client",
        clientHost: "client.example",
        requestedScopes: ["notes:read"],
        existingConnection: null,
      });
      expect(result.ok && result.scopes.map((option) => option.scope)).toEqual([
        "notes:read",
        "notes:write",
      ]);
    });
  });

  it("never redirects to an unregistered redirect_uri", async () => {
    await withTestApp(async (app) => {
      await expect(
        app.callAs("u1")("authorize/describe", {
          query: toQueryString({
            ...baseParams,
            redirect_uri: "https://evil.example/cb",
          }),
        }),
      ).rejects.toThrow(/redirect_uri isn't one of/);
    });
  });

  it("redirects other problems back to the client", async () => {
    await withTestApp(async (app) => {
      const result = await app.callAs("u1")("authorize/describe", {
        query: toQueryString({ ...baseParams, scope: "notes:delete" }),
      });
      expect(result).toMatchObject({
        ok: false,
        error: "invalid_scope",
      });
      expect(
        !result.ok && new URL(result.redirectTo).searchParams.get("state"),
      ).toBe("xyz");
    });
  });

  it("refuses localhost client IDs unless allowed", async () => {
    await withTestApp(async (app) => {
      await expect(
        app.callAs("u1")("authorize/describe", {
          query: toQueryString({
            ...baseParams,
            client_id: "http://localhost:5555/client.json",
          }),
        }),
      ).rejects.toThrow(/localhost/);
    });
  });

  it("sends the user back with access_denied when they deny", async () => {
    await withTestApp(async (app) => {
      const { redirectTo } = await app.callAs("u1")("authorize/deny", {
        query: toQueryString(baseParams),
      });
      const url = new URL(redirectTo);
      expect(url.searchParams.get("error")).toBe("access_denied");
      expect(url.searchParams.get("iss")).toBe(app.serverUrl);
    });
  });
});

describe("tokens", () => {
  it("issues tokens for an approved request, with implied scopes", async () => {
    await withTestApp(async (app) => {
      const tokens = await app.authorize("u1", { scopes: ["notes:write"] });
      expect(tokens.access_token).toMatch(/^mcp_at_/);
      expect(tokens.refresh_token).toMatch(/^mcp_rt_/);
      expect(tokens.scope).toBe("notes:read notes:write");
      expect(getActiveConnections(app.store)).toMatchObject([
        { clientName: "Test Client", scopes: ["notes:read", "notes:write"] },
      ]);
    });
  });

  it("rejects a wrong PKCE verifier", async () => {
    await withTestApp(async (app) => {
      const { code } = await app.authorize("u1");
      const { code: freshCode } = await app.approve("u1");
      expect(freshCode).not.toBe(code);
      const response = await app.send(
        "/mcp/oauth/token",
        createTokenRequest({
          grant_type: "authorization_code",
          code: freshCode,
          redirect_uri: REDIRECT_URI,
          client_id: CLIENT_ID,
          code_verifier: "wrong".repeat(10),
        }),
      );
      expect(response.status).toBe(400);
      expect(await response.json()).toMatchObject({
        error: "invalid_grant",
        error_description: "PKCE verification failed.",
      });
    });
  });

  it("refuses a code exchange that names another resource", async () => {
    await withTestApp(async (app) => {
      const exchange = async (resource: string) => {
        const { code, verifier } = await app.approve("u1");
        return app.send(
          "/mcp/oauth/token",
          createTokenRequest({
            grant_type: "authorization_code",
            code,
            redirect_uri: REDIRECT_URI,
            client_id: CLIENT_ID,
            code_verifier: verifier,
            resource,
          }),
        );
      };

      const otherResponse = await exchange("https://other.example/mcp");
      expect(otherResponse.status).toBe(400);
      expect(await otherResponse.json()).toMatchObject({
        error: "invalid_target",
      });
      expect(getActiveConnections(app.store)).toHaveLength(0);

      expect((await exchange(`${app.serverUrl}/mcp/`)).status).toBe(200);
    });
  });

  it("rejects malformed or non-object JSON bodies", async () => {
    await withTestApp(async (app) => {
      for (const body of ["null", "[]", '"grant_type"', "{"]) {
        const response = await app.send("/mcp/oauth/token", {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body,
        });
        expect(response.status).toBe(400);
        expect(await response.json()).toMatchObject({
          error: "invalid_request",
        });
      }
    });
  });

  it("revokes the connection when a code is used twice", async () => {
    await withTestApp(async (app) => {
      const first = await app.authorize("u1");
      const replay = await app.send(
        "/mcp/oauth/token",
        createTokenRequest({
          grant_type: "authorization_code",
          code: first.code,
          redirect_uri: REDIRECT_URI,
          client_id: CLIENT_ID,
          code_verifier: first.verifier,
        }),
      );
      expect(await replay.json()).toMatchObject({ error: "invalid_grant" });
      expect(getActiveConnections(app.store)).toEqual([]);
      expect((await app.rawCall(first.access_token, "list_notes")).status).toBe(
        401,
      );
    });
  });

  it("rotates refresh tokens and treats reuse as theft", async () => {
    await withTestApp(async (app) => {
      const { refresh_token } = await app.authorize("u1");
      const rotated = await (
        await app.send(
          "/mcp/oauth/token",
          createTokenRequest({ grant_type: "refresh_token", refresh_token }),
        )
      ).json();
      expect(rotated.access_token).toMatch(/^mcp_at_/);
      expect(rotated.refresh_token).not.toBe(refresh_token);

      const reused = await app.send(
        "/mcp/oauth/token",
        createTokenRequest({ grant_type: "refresh_token", refresh_token }),
      );
      expect(await reused.json()).toMatchObject({ error: "invalid_grant" });
      expect(
        (await app.rawCall(rotated.access_token, "list_notes")).status,
      ).toBe(401);
    });
  });

  it("revokes an access token at the revocation endpoint", async () => {
    await withTestApp(async (app) => {
      const { access_token } = await app.authorize("u1");
      const revokeResponse = await app.send(
        "/mcp/oauth/revoke",
        createTokenRequest({ token: access_token }),
      );
      expect(revokeResponse.status).toBe(200);
      expect((await app.rawCall(access_token, "list_notes")).status).toBe(401);
    });
  });

  it("rejects tampered tokens, tokens of another kind, and another secret's tokens", async () => {
    await withTestApp(async (app) => {
      const { access_token, refresh_token } = await app.authorize("u1");
      const tampered =
        access_token.slice(0, -2) + (access_token.endsWith("A") ? "BB" : "AA");
      expect((await app.rawCall(tampered, "list_notes")).status).toBe(401);
      expect((await app.rawCall(refresh_token, "list_notes")).status).toBe(401);
      await withTestApp(
        async (otherApp) => {
          expect(
            (await otherApp.rawCall(access_token, "list_notes")).status,
          ).toBe(401);
        },
        { secret: "another-secret-that-is-at-least-32-bytes" },
      );
      expect((await app.rawCall(access_token, "list_notes")).status).toBe(200);
    });
  });

  it("stores no codes or tokens, only the connection", async () => {
    await withTestApp(async (app) => {
      await app.authorize("u1");
      expect([...app.store.records.connections.values()]).toMatchObject([
        { userId: "u1", refreshGeneration: 0 },
      ]);
    });
  });

  it("doesn't revoke anything when a replayed code has the wrong verifier", async () => {
    await withTestApp(async (app) => {
      const first = await app.authorize("u1");
      const replay = await app.send(
        "/mcp/oauth/token",
        createTokenRequest({
          grant_type: "authorization_code",
          code: first.code,
          redirect_uri: REDIRECT_URI,
          client_id: CLIENT_ID,
          code_verifier: "wrong".repeat(10),
        }),
      );
      expect(await replay.json()).toMatchObject({
        error: "invalid_grant",
        error_description: "PKCE verification failed.",
      });
      expect((await app.rawCall(first.access_token, "list_notes")).status).toBe(
        200,
      );
    });
  });

  it("revokes only the connection a reused code made, and never makes another", async () => {
    await withTestApp(async (app) => {
      const first = await app.authorize("u1");
      const second = await app.authorize("u1");
      const reuse = () =>
        app.send(
          "/mcp/oauth/token",
          createTokenRequest({
            grant_type: "authorization_code",
            code: second.code,
            redirect_uri: REDIRECT_URI,
            client_id: CLIENT_ID,
            code_verifier: second.verifier,
          }),
        );
      expect(await (await reuse()).json()).toMatchObject({
        error: "invalid_grant",
      });
      expect(await (await reuse()).json()).toMatchObject({
        error: "invalid_grant",
      });
      expect(getActiveConnections(app.store)).toHaveLength(1);
      expect((await app.rawCall(first.access_token, "list_notes")).status).toBe(
        200,
      );
    });
  });

  it("keeps two installs of one client working", async () => {
    await withTestApp(async (app) => {
      const laptop = await app.authorize("u1");
      const desktop = await app.authorize("u1");
      for (const install of [laptop, desktop]) {
        const response = await app.send(
          "/mcp/oauth/token",
          createTokenRequest({
            grant_type: "refresh_token",
            refresh_token: install.refresh_token,
            client_id: CLIENT_ID,
          }),
        );
        expect(response.status).toBe(200);
      }
    });
  });

  it("refuses redirect URIs that aren't https or loopback http", async () => {
    for (const redirectUri of [
      "javascript:alert(1)//",
      "http://evil.example/cb",
    ]) {
      await withTestApp(
        async (app) => {
          await expect(
            app.callAs("u1")("authorize/describe", {
              query: toQueryString({
                response_type: "x",
                client_id: CLIENT_ID,
                redirect_uri: redirectUri,
              }),
            }),
          ).rejects.toThrow(/must use https/);
        },
        {},
        {
          fetchClientMetadata: async (url) => ({
            client_id: url.toString(),
            client_name: "Evil",
            redirect_uris: [redirectUri],
          }),
        },
      );
    }
  });

  it("gives connections made before any scopes were declared no scopes", async () => {
    const store = createMemoryStore();
    let accessToken = "";
    let sharedServerUrl = "";
    await withTestApp(
      async (before) => {
        sharedServerUrl = before.serverUrl;
        const result = await before.authorize("u1", { scopes: [] });
        accessToken = result.access_token;
        expect([...store.records.connections.values()]).toMatchObject([
          { scopes: [], requestedScopes: [] },
        ]);
      },
      { store, scopes: {}, tools: [] },
    );
    await withTestApp(
      async (after) => {
        const connection = await after.connect(accessToken);
        expect((await connection.toolNames()).sort()).toEqual([
          "explode",
          "whoami",
        ]);
      },
      {
        store,
        insufficientScope: "hide",
        urls: {
          serverUrl: sharedServerUrl,
          frontendUrl: FRONTEND_URL,
          consentPath: "/mcp/connect",
          confirmPath: (actionId) => `/mcp/confirm?action=${actionId}`,
        },
      },
    );
  });

  it("merges scopes across multiple authorizations for the same user and client", async () => {
    await withTestApp(async (app) => {
      await app.authorize("u1", { scopes: ["notes:read"] });
      await app.authorize("u1", {
        scopes: ["notes:write"],
        requireConfirmation: false,
      });
      expect(await app.listConnections("u1")).toMatchObject([
        { scopes: ["notes:read", "notes:write"], requireConfirmation: false },
      ]);
    });
  });
});

describe("connections", () => {
  it("applies narrowed scopes and revocation on the next call", async () => {
    await withTestApp(async (app) => {
      const { access_token } = await app.authorize("u1", {
        scopes: ["notes:write"],
      });
      const [connection] = await app.listConnections("u1");

      await app.callAs("u1")("connections/update", {
        clientId: connection!.clientId,
        scopes: ["notes:read"],
      });
      expect(
        (await app.rawCall(access_token, "create_note", { text: "hi" })).status,
      ).toBe(403);

      await app.callAs("u1")("connections/revoke", {
        clientId: connection!.clientId,
      });
      expect((await app.rawCall(access_token, "list_notes")).status).toBe(401);
    });
  });

  it("never grants more than the client asked for", async () => {
    await withTestApp(async (app) => {
      await app.authorize("u1", {
        scopes: ["notes:read"],
        requested: ["notes:read"],
      });
      const [connection] = await app.listConnections("u1");
      const updated = await app.callAs("u1")("connections/update", {
        clientId: connection!.clientId,
        scopes: ["notes:write"],
      });
      expect(updated.scopes).toEqual(["notes:read"]);
    });
  });

  it("writes only the fields an edit changes", async () => {
    await withTestApp(async (app) => {
      await app.authorize("u1", { scopes: ["notes:read", "notes:write"] });
      const [connection] =
        await app.store.connections.listActiveConnections("u1");
      await app.store.connections.updateConnection(connection!.id, {
        requireConfirmation: false,
      });
      // Simulate a scope edit that read the connection before approvals were turned off.
      const originalList = app.store.connections.listActiveConnections;
      app.store.connections.listActiveConnections = async () => [connection!];

      await app.callAs("u1")("connections/update", {
        clientId: connection!.clientId,
        scopes: ["notes:read"],
      });
      app.store.connections.listActiveConnections = originalList;
      expect(await app.listConnections("u1")).toMatchObject([
        { scopes: ["notes:read"], requireConfirmation: false },
      ]);
    });
  });

  it("validates app endpoint bodies and returns 404 for unknown endpoints", async () => {
    await withTestApp(async (app) => {
      await app.authorize("u1");
      const listed = await app.callAs("u1")("connections/list", {});
      expect(listed.connections).toHaveLength(1);

      const invalidResponse = await app.send("/mcp-app/connections/update", {
        method: "POST",
        headers: {
          "Content-Type": "application/json",
          "x-test-user-id": "u1",
        },
        body: JSON.stringify({ clientId: 42 }),
      });
      expect(invalidResponse.status).toBe(400);

      const unknownResponse = await app.send("/mcp-app/nope", {
        method: "POST",
        headers: {
          "Content-Type": "application/json",
          "x-test-user-id": "u1",
        },
        body: JSON.stringify({}),
      });
      expect(unknownResponse.status).toBe(404);
    });
  });

  it("hides other users' connections", async () => {
    await withTestApp(async (app) => {
      await app.authorize("u1");
      const [connection] = await app.listConnections("u1");
      await expect(
        app.callAs("u2")("connections/revoke", {
          clientId: connection!.clientId,
        }),
      ).rejects.toThrow(/not found/);
    });
  });

  it("groups multiple installs of one client and revokes all of them together", async () => {
    await withTestApp(async (app) => {
      const laptop = await app.authorize("u1");
      const desktop = await app.authorize("u1");
      const listed = await app.listConnections("u1");
      expect(listed).toHaveLength(1);

      await app.callAs("u1")("connections/revoke", {
        clientId: listed[0]!.clientId,
      });
      for (const install of [laptop, desktop]) {
        expect(
          (await app.rawCall(install.access_token, "list_notes")).status,
        ).toBe(401);
      }
    });
  });
});

function createTokenRequest(params: Record<string, string>): RequestInit {
  return {
    method: "POST",
    headers: { "Content-Type": "application/x-www-form-urlencoded" },
    body: new URLSearchParams(params),
  };
}

function getActiveConnections(store: ReturnType<typeof createMemoryStore>) {
  return [...store.records.connections.values()].filter(
    (connection) => !connection.revokedAt,
  );
}
