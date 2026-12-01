import { afterEach, describe, expect, it } from "vitest";
import { z } from "zod";
import { defineMcpTool } from "../src/node";
import { createTestApp, type TestApp } from "./helpers";

let open: { close: () => Promise<void> }[] = [];
afterEach(async () => {
  for (const c of open) await c.close();
  open = [];
});

async function connected(app: TestApp) {
  const { access_token } = await app.authorize("u1");
  const conn = await app.connect(access_token);
  open.push(conn);
  return { ...conn, access_token };
}

describe("tools", () => {
  it("advertises the server's name and instructions", async () => {
    const { client } = await connected(createTestApp());
    expect(client.getServerVersion()).toMatchObject({
      name: "notes",
      title: "Notes",
    });
    expect(client.getInstructions()).toBe(
      "Notes keeps short notes. Use list_notes first.",
    );
  });

  it("lists tools with schemas and annotations, plus whoami", async () => {
    const { client } = await connected(createTestApp());
    const { tools } = await client.listTools();
    const byName = Object.fromEntries(tools.map((t) => [t.name, t]));
    expect(Object.keys(byName).sort()).toEqual([
      "create_note",
      "delete_note",
      "explode",
      "list_notes",
      "whoami",
    ]);
    expect(byName.list_notes!.annotations).toMatchObject({
      readOnlyHint: true,
    });
    expect(byName.create_note!.inputSchema.required).toEqual(["text"]);
  });

  it("runs tools as the connected user and returns structured content", async () => {
    const app = createTestApp();
    const { call } = await connected(app);
    const created = await call("create_note", { text: "buy milk" });
    expect(created.structuredContent).toEqual({ id: "1", text: "buy milk" });
    expect(app.notes).toEqual([{ id: "1", userId: "u1", text: "buy milk" }]);
    expect((await call("list_notes")).structuredContent).toEqual({
      notes: [{ id: "1", text: "buy milk" }],
    });
  });

  it("returns actions that give back nothing, and array outputs, in every era", async () => {
    const app = createTestApp({
      tools: [
        defineMcpTool({
          name: "touch",
          description: "Returns nothing.",
          input: z.object({}),
          operation: async () => undefined,
        }),
        defineMcpTool({
          name: "list_ids",
          description: "Returns an array.",
          input: z.object({}),
          output: z.array(z.string()),
          operation: async () => ["a", "b"],
        }),
      ],
    });
    const { access_token } = await app.authorize("u1");
    for (const era of ["modern", "legacy"] as const) {
      const conn = await app.connect(access_token, { era });
      open.push(conn);
      const touched = await conn.call("touch");
      expect(touched.isError).toBeFalsy();
      expect(touched.content).toEqual([{ type: "text", text: "null" }]);
      const listed = await conn.call("list_ids");
      expect(listed.isError).toBeFalsy();
      expect(JSON.stringify(listed.structuredContent)).toContain('"a"');
    }
  });

  it("calls the operation with the user and context.mcp", async () => {
    const seen: unknown[] = [];
    const app = createTestApp({
      tools: [
        defineMcpTool({
          name: "inspect",
          description: "Returns what the operation saw.",
          input: z.object({ n: z.number() }),
          operation: async (args, context) => {
            seen.push({ args, context });
            return { ok: true };
          },
        }),
      ],
    });
    const { call } = await connected(app);
    await call("inspect", { n: 1 });
    expect(seen).toEqual([
      {
        args: { n: 1 },
        context: {
          user: { id: "u1", username: "alice" },
          mcp: {
            connection: {
              id: expect.any(String),
              clientId: "https://client.example/oauth/metadata.json",
              clientName: "Test Client",
            },
          },
        },
      },
    ]);
  });

  it("applies input transforms once", async () => {
    const seen: unknown[] = [];
    const app = createTestApp({
      tools: [
        defineMcpTool({
          name: "shout",
          description: "Adds an exclamation mark.",
          input: z.object({ text: z.string().transform((t) => `${t}!`) }),
          operation: async (args) => {
            seen.push(args);
            return {};
          },
        }),
      ],
    });
    const { call } = await connected(app);
    await call("shout", { text: "hi" });
    expect(seen).toEqual([{ text: "hi!" }]);
  });

  it("sends the result as JSON, the same value in structured and text content", async () => {
    const app = createTestApp({
      tools: [
        defineMcpTool({
          name: "dated",
          description: "Returns a date and a symbol key.",
          input: z.object({}),
          operation: async () => ({
            at: new Date(0),
            [Symbol("internal")]: true,
          }),
        }),
      ],
    });
    const { call } = await connected(app);
    const result = await call("dated");
    expect(result.structuredContent).toEqual({
      at: "1970-01-01T00:00:00.000Z",
    });
    expect(result.content).toEqual([
      { type: "text", text: JSON.stringify(result.structuredContent) },
    ]);
  });

  it("reports a result that doesn't match the output schema as an internal error", async () => {
    const app = createTestApp({
      tools: [
        defineMcpTool({
          name: "wrong",
          description: "Returns the wrong shape.",
          input: z.object({}),
          output: z.object({ id: z.string() }),
          operation: async () => ({ id: 1 }) as unknown as { id: string },
        }),
      ],
    });
    const { call } = await connected(app);
    const result = await call("wrong");
    expect(result.isError).toBe(true);
    expect(JSON.stringify(result.content)).toContain("internal:");
  });

  it("refuses schemas that can't be sent as JSON, naming the tool", () => {
    const tool = (input: z.ZodObject, output?: z.ZodType) =>
      createTestApp({
        tools: [
          defineMcpTool({
            name: "bad",
            description: "Has a bad schema.",
            input,
            output,
            operation: async () => ({}),
          }),
        ],
      });
    expect(() => tool(z.object({ at: z.date() }))).toThrow(
      /MCP tool "bad": its input schema can't be sent as JSON \(Date cannot be represented/,
    );
    expect(() =>
      tool(z.object({}), z.object({ n: z.string().transform(Number) })),
    ).toThrow(/its output schema can't be sent as JSON/);
    expect(() => tool(z.object({ at: z.iso.datetime() }))).not.toThrow();
  });

  it("whoami reports the user", async () => {
    const { call } = await connected(createTestApp());
    expect((await call("whoami")).structuredContent).toEqual({
      user: { id: "u1", username: "alice" },
      client: {
        id: "https://client.example/oauth/metadata.json",
        name: "Test Client",
      },
    });
  });

  it("can turn whoami off", async () => {
    const { toolNames } = await connected(createTestApp({ whoami: false }));
    expect(await toolNames()).not.toContain("whoami");
  });

  it("maps errors to codes with next steps, and hides internal details", async () => {
    const { call } = await connected(createTestApp());
    const notFound = await call("delete_note", { id: "404" });
    expect(notFound.isError).toBe(true);
    expect(notFound.content).toEqual([
      {
        type: "text",
        text: "not_found: Note 404 not found. Use list_notes to find valid IDs.",
      },
    ]);

    expect((await call("explode", { kind: "tool" })).content).toEqual([
      { type: "text", text: "conflict: Already exploded. Try something else." },
    ]);
    const internal = await call("explode", { kind: "internal" });
    expect(JSON.stringify(internal.content)).not.toContain("hunter2");
    expect(JSON.stringify(internal.content)).toContain("internal:");
  });

  it("rejects invalid input before the handler runs", async () => {
    const app = createTestApp();
    const { call } = await connected(app);
    const result = await call("create_note", { text: "" });
    expect(result.isError).toBe(true);
    expect(app.notes).toEqual([]);
  });
});
