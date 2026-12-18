import type { ElicitRequest } from "@modelcontextprotocol/client";
import { describe, expect, it, vi } from "vitest";
import { z } from "zod";
import { defineMcpTool } from "../src/node";
import type { ConfirmationEnvelope } from "../src/node/confirmations";
import { FRONTEND_URL, type TestApp, withTestApp } from "./helpers";
import { createMemoryStore } from "./memoryStore";

const URL_MODE_CAPABILITIES = { elicitation: { url: {} } };

function readStructuredContent(result: { structuredContent?: unknown }) {
  return result.structuredContent as ConfirmationEnvelope;
}

function getActionIdFromUrl(url: string): string {
  return new URL(url).searchParams.get("action")!;
}

describe("approval", () => {
  it("stores an error outcome when the result can't be saved, so the client hears back", async () => {
    await withTestApp(
      async (app) => {
        const { callTool } = await app.connectAs("u1");
        const { actionId } = readStructuredContent(await callTool("wipe"));
        const summary = await app.callAs("u1")("actions/approve", {
          actionId: actionId!,
        });
        expect(summary).toMatchObject({
          status: "approved",
          outcome: {
            ok: false,
            error: { message: "It ran, but its result couldn't be saved." },
          },
        });
        const report = await callTool("wipe");
        expect(report.isError).toBe(true);
        expect(JSON.stringify(report.content)).toContain("couldn't be saved");
      },
      {
        tools: [
          defineMcpTool({
            name: "wipe",
            description: "Can't be undone.",
            input: z.object({}),
            destructive: true,
            operation: async () => ({ count: 10n }),
          }),
        ],
      },
    );
  });
});

describe("without confirmation", () => {
  it("runs right away when the connection turned confirmations off", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const { callTool } = await app.connectAs("u1", {
        requireConfirmation: false,
      });
      expect(
        readStructuredContent(await callTool("delete_note", { id: "n1" })),
      ).toEqual({
        status: "completed",
        result: { id: "n1" },
      });
      expect(app.notes).toEqual([]);
    });
  });
});

describe("the confirm link", () => {
  it("returns a link, runs the tool when the user approves, and reports the result once", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const { callTool } = await app.connectAs("u1");

      const first = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      expect(first).toMatchObject({
        status: "confirmation_required",
        actionId: expect.any(String),
      });
      if (first.status !== "confirmation_required") {
        throw new Error("Expected confirmation_required");
      }
      expect(first.confirmUrl).toBe(
        `${FRONTEND_URL}/mcp/confirm?action=${first.actionId}`,
      );
      expect(app.notes).toHaveLength(1);

      const summary = await app.callAs("u1")("actions/get", {
        actionId: first.actionId,
      });
      expect(summary).toMatchObject({
        status: "pending",
        toolName: "delete_note",
        toolTitle: "Delete a note",
        summary: { title: "Delete note n1", details: "buy milk" },
        args: { id: "n1" },
        clientName: "Test Client",
        clientHost: "client.example",
      });

      const approved = await app.callAs("u1")("actions/approve", {
        actionId: first.actionId,
      });
      expect(approved).toMatchObject({
        status: "approved",
        outcome: { ok: true, result: { id: "n1" } },
      });
      expect(app.notes).toEqual([]);

      expect(
        readStructuredContent(await callTool("delete_note", { id: "n1" })),
      ).toMatchObject({
        status: "completed",
        result: { id: "n1" },
        actionId: first.actionId,
      });
      const third = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      expect(third.status).toBe("confirmation_required");
      expect(third.actionId).not.toBe(first.actionId);
    });
  });

  it("hands back the same link for the same call while it's pending", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const { callTool } = await app.connectAs("u1");
      const first = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      const second = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      expect(second.actionId).toBe(first.actionId);
    });
  });

  it("refuses arguments too large to ask the user about", async () => {
    await withTestApp(async (app) => {
      const { callTool } = await app.connectAs("u1");
      const result = await callTool("delete_note", { id: "x".repeat(20_000) });
      expect(result.isError).toBe(true);
      expect(JSON.stringify(result.content)).toContain("invalid_input");
    });
  });

  it("refuses new requests while 20 wait for the user's decision", async () => {
    await withTestApp(async (app) => {
      const { callTool } = await app.connectAs("u1");
      for (let i = 0; i < 20; i++) {
        await callTool("delete_note", { id: `n${i}` });
      }
      const result = await callTool("delete_note", { id: "one more" });
      expect(result.isError).toBe(true);
      expect(JSON.stringify(result.content)).toContain("rate_limited");
    });
  });

  it("tells the agent once that the user denied it", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const { callTool } = await app.connectAs("u1");
      const { actionId } = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      await app.callAs("u1")("actions/deny", { actionId: actionId! });
      expect(
        readStructuredContent(await callTool("delete_note", { id: "n1" })),
      ).toMatchObject({
        status: "denied",
        actionId,
      });
      expect(app.notes).toHaveLength(1);
    });
  });

  it("reports the tool's error if it fails after approval", async () => {
    await withTestApp(async (app) => {
      const { callTool } = await app.connectAs("u1");
      const { actionId } = readStructuredContent(
        await callTool("delete_note", { id: "missing" }),
      );
      const summary = await app.callAs("u1")("actions/approve", {
        actionId: actionId!,
      });
      expect(summary).toMatchObject({
        status: "approved",
        outcome: {
          ok: false,
          error: { code: "not_found" },
        },
      });
      const result = await callTool("delete_note", { id: "missing" });
      expect(result.isError).toBe(true);
      expect(result.content).toEqual([
        {
          type: "text",
          text: "not_found: Note missing not found. Use list_notes to find valid IDs.",
        },
      ]);
    });
  });

  it("can only be approved once, by its own user", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const { callTool } = await app.connectAs("u1");
      const { actionId } = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      await expect(
        app.callAs("u2")("actions/get", { actionId: actionId! }),
      ).rejects.toThrow(/isn't valid for your account/);
      await expect(
        app.callAs("u2")("actions/approve", { actionId: actionId! }),
      ).rejects.toThrow(/isn't valid for your account/);
      await app.callAs("u1")("actions/approve", { actionId: actionId! });
      await expect(
        app.callAs("u1")("actions/approve", { actionId: actionId! }),
      ).rejects.toThrow(/approved and can't be approved/);
    });
  });

  it("doesn't run if the connection was revoked before approval", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const { callTool } = await app.connectAs("u1");
      const { actionId } = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      const [connection] = await app.listConnections("u1");
      await app.callAs("u1")("connections/revoke", {
        clientId: connection!.clientId,
      });
      const summary = await app.callAs("u1")("actions/approve", {
        actionId: actionId!,
      });
      expect(summary).toMatchObject({
        status: "approved",
        outcome: {
          ok: false,
          error: { code: "unauthorized" },
        },
      });
      expect(app.notes).toHaveLength(1);
    });
  });
});

describe("races and failures", () => {
  it("reports an outcome to only one of two check-backs at once", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const { callTool } = await app.connectAs("u1");
      const { actionId } = readStructuredContent(
        await callTool("delete_note", { id: "n1" }),
      );
      await app.callAs("u1")("actions/approve", { actionId: actionId! });
      const statuses = (
        await Promise.all([
          callTool("delete_note", { id: "n1" }),
          callTool("delete_note", { id: "n1" }),
        ])
      ).map((result) => readStructuredContent(result).status);
      expect(statuses.sort()).toEqual(["completed", "confirmation_required"]);
    });
  });

  it("can't approve an action that expired, even one already loaded", async () => {
    let now = new Date("2026-11-12T10:00:00Z");
    const store = createMemoryStore();
    await withTestApp(
      async (app) => {
        app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
        const { callTool } = await app.connectAs("u1");
        const { actionId } = readStructuredContent(
          await callTool("delete_note", { id: "n1" }),
        );
        now = new Date("2026-11-12T10:16:00Z");
        expect(
          await store.pendingActions.decidePendingAction(
            actionId!,
            "approved",
            now,
          ),
        ).toEqual({ status: "conflict" });
        expect(app.notes).toHaveLength(1);
      },
      { store },
      { now: () => now },
    );
  });

  it("tells the agent the outcome is unknown when the server stopped mid-run", async () => {
    let now = new Date("2026-11-12T10:00:00Z");
    const store = createMemoryStore();
    await withTestApp(
      async (app) => {
        app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
        const { callTool } = await app.connectAs("u1");
        const { actionId } = readStructuredContent(
          await callTool("delete_note", { id: "n1" }),
        );
        await store.pendingActions.decidePendingAction(
          actionId!,
          "approved",
          now,
        );

        expect(
          readStructuredContent(await callTool("delete_note", { id: "n1" })),
        ).toMatchObject({
          status: "confirmation_required",
          actionId,
        });
        now = new Date("2026-11-12T10:06:00Z");
        const stuck = await callTool("delete_note", { id: "n1" });
        expect(stuck.isError).toBe(true);
        expect(JSON.stringify(stuck.content)).toContain("unknown_outcome");
        const next = readStructuredContent(
          await callTool("delete_note", { id: "n1" }),
        );
        expect(next.actionId).not.toBe(actionId);
      },
      { store },
      { now: () => now },
    );
  });

  it("makes a new request for the same call long after an uncollected approval", async () => {
    let now = new Date("2026-11-12T10:00:00Z");
    await withTestApp(
      async (app) => {
        app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
        const { access_token, refresh_token } = await app.authorize("u1");
        const connection = await app.connect(access_token);
        const { actionId } = readStructuredContent(
          await connection.callTool("delete_note", { id: "n1" }),
        );
        await app.callAs("u1")("actions/approve", { actionId: actionId! });

        now = new Date("2026-11-12T11:01:00Z");
        const refreshed = (await (
          await app.send("/mcp/oauth/token", {
            method: "POST",
            headers: { "Content-Type": "application/x-www-form-urlencoded" },
            body: new URLSearchParams({
              grant_type: "refresh_token",
              refresh_token,
            }),
          })
        ).json()) as { access_token: string };
        const later = await app.connect(refreshed.access_token);
        expect(
          readStructuredContent(
            await later.callTool("delete_note", { id: "n1" }),
          ),
        ).toMatchObject({ status: "confirmation_required" });
      },
      {},
      { now: () => now },
    );
  });

  it("applies input transforms once on approval", async () => {
    const operation = vi.fn(async () => ({}));
    await withTestApp(
      async (app) => {
        const { callTool } = await app.connectAs("u1");
        const { actionId } = readStructuredContent(
          await callTool("shout", { text: "hi" }),
        );
        await app.callAs("u1")("actions/approve", { actionId: actionId! });
        expect(operation).toHaveBeenCalledTimes(1);
        expect(operation).toHaveBeenCalledWith(
          { text: "hi!" },
          expect.anything(),
        );
      },
      {
        tools: [
          defineMcpTool({
            name: "shout",
            description: "Can't be undone.",
            input: z.object({
              text: z.string().transform((text) => `${text}!`),
            }),
            destructive: true,
            operation,
          }),
        ],
      },
    );
  });
});

describe("URL-mode elicitation", () => {
  type ElicitDecision = "accept" | "decline" | "cancel";

  async function connectUrlClient(
    app: TestApp,
    decide: (actionId: string) => ElicitDecision | Promise<ElicitDecision>,
  ) {
    const onElicit = vi.fn(async (params: ElicitRequest["params"]) => {
      if (params.mode !== "url") {
        throw new Error(`Expected URL elicitation, got ${params.mode}`);
      }
      return { action: await decide(getActionIdFromUrl(params.url)) };
    });
    const connection = await app.connectAs("u1", {
      capabilities: URL_MODE_CAPABILITIES,
      onElicit,
    });
    return { ...connection, onElicit };
  }

  it("opens the confirm page, and returns the result once the user approves", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const client = await connectUrlClient(
        app,
        async (actionId): Promise<"accept"> => {
          expect(app.notes).toHaveLength(1);
          await app.callAs("u1")("actions/approve", { actionId });
          return "accept";
        },
      );
      expect(
        readStructuredContent(
          await client.callTool("delete_note", { id: "n1" }),
        ),
      ).toMatchObject({ status: "completed", result: { id: "n1" } });
      expect(client.onElicit).toHaveBeenCalledTimes(1);
      expect(client.onElicit).toHaveBeenCalledWith({
        mode: "url",
        url: expect.stringMatching(/\/mcp\/confirm\?action=/),
        message: "Approve in Notes: Delete note n1",
      });
      expect(app.notes).toEqual([]);
    });
  });

  it("waits for a decision made after the page opened", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const client = await connectUrlClient(app, (actionId) => {
        setTimeout(
          () => void app.callAs("u1")("actions/approve", { actionId }),
          50,
        );
        return "accept";
      });
      expect(
        readStructuredContent(
          await client.callTool("delete_note", { id: "n1" }),
        ),
      ).toMatchObject({ status: "completed" });
      expect(client.onElicit).toHaveBeenCalledTimes(1);
    });
  });

  it("withdraws the request when the user declines to open the page", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const client = await connectUrlClient(app, () => "decline");
      expect(
        readStructuredContent(
          await client.callTool("delete_note", { id: "n1" }),
        ),
      ).toMatchObject({ status: "denied" });
      expect(app.notes).toHaveLength(1);
    });
  });

  it("falls back to the link when the user doesn't decide in time", async () => {
    await withTestApp(async (app) => {
      app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
      const client = await connectUrlClient(app, () => "accept");
      const result = readStructuredContent(
        await client.callTool("delete_note", { id: "n1" }),
      );
      expect(result).toMatchObject({
        status: "confirmation_required",
        confirmUrl: expect.stringContaining("/mcp/confirm?action="),
      });
      expect(app.notes).toHaveLength(1);
    });
  }, 10_000);
});

describe("with elicitation turned off", () => {
  it("gives the link even to clients that support URL mode", async () => {
    await withTestApp(
      async (app) => {
        app.notes.push({ id: "n1", userId: "u1", text: "buy milk" });
        const onElicit = vi.fn(async () => ({ action: "accept" as const }));
        const { callTool } = await app.connectAs("u1", {
          capabilities: URL_MODE_CAPABILITIES,
          onElicit,
        });
        expect(
          readStructuredContent(await callTool("delete_note", { id: "n1" })),
        ).toMatchObject({
          status: "confirmation_required",
          confirmUrl: expect.stringContaining("/mcp/confirm?action="),
        });
        expect(onElicit).not.toHaveBeenCalled();
      },
      { enableElicitation: false },
    );
  });
});

describe("cleanup", () => {
  it("drops actions a day after they expire, when any connection makes a new one", async () => {
    let now = new Date("2026-11-12T10:00:00Z");
    const store = createMemoryStore();
    await withTestApp(
      async (app) => {
        app.notes.push(
          { id: "n1", userId: "u1", text: "a" },
          { id: "n2", userId: "u1", text: "b" },
        );
        const { callTool } = await app.connectAs("u1");
        await callTool("delete_note", { id: "n1" });
        expect(store.records.pendingActions.size).toBe(1);

        now = new Date("2026-11-13T12:00:00Z");
        const later = await app.connectAs("u1");
        await later.callTool("delete_note", { id: "n2" });
        await new Promise((resolve) => setTimeout(resolve, 10));
        expect(
          [...store.records.pendingActions.values()].map(
            (action) => action.args,
          ),
        ).toEqual([{ id: "n2" }]);
      },
      { store },
      { now: () => now },
    );
  });
});
