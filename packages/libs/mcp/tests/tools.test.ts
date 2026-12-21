import { describe, expect, it, vi } from "vitest";
import { z } from "zod";
import { defineMcpTool } from "../src/node";
import { CLIENT_ID, withTestApp } from "./helpers";

describe("tools", () => {
  it("advertises the server's name and instructions", async () => {
    await withTestApp(async (app) => {
      const { client } = await app.connectAs("u1");
      expect(client.getServerVersion()).toMatchObject({
        name: "notes",
        title: "Notes",
      });
      expect(client.getInstructions()).toBe(
        "Notes keeps short notes. Use list_notes first.",
      );
    });
  });

  it("lists tools with schemas and annotations, plus whoami", async () => {
    await withTestApp(async (app) => {
      const { client } = await app.connectAs("u1");
      const { tools } = await client.listTools();
      const byName = Object.fromEntries(tools.map((tool) => [tool.name, tool]));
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
  });

  it("runs tools as the connected user and returns structured content", async () => {
    await withTestApp(async (app) => {
      const { callTool } = await app.connectAs("u1");
      const created = await callTool("create_note", { text: "buy milk" });
      expect(created.structuredContent).toEqual({ id: "1", text: "buy milk" });
      expect(app.notes).toEqual([{ id: "1", userId: "u1", text: "buy milk" }]);
      expect((await callTool("list_notes")).structuredContent).toEqual({
        notes: [{ id: "1", text: "buy milk" }],
      });
    });
  });

  it("returns actions that give back nothing, and array outputs, in every era", async () => {
    await withTestApp(
      async (app) => {
        const { access_token } = await app.authorize("u1");
        for (const era of ["modern", "legacy"] as const) {
          const connection = await app.connect(access_token, { era });
          const touched = await connection.callTool("touch");
          expect(touched.isError).toBeFalsy();
          expect(touched.content).toEqual([{ type: "text", text: "null" }]);
          const listed = await connection.callTool("list_ids");
          expect(listed.isError).toBeFalsy();
          const expectedStructured =
            era === "legacy" ? { result: ["a", "b"] } : ["a", "b"];
          expect(listed.structuredContent).toEqual(expectedStructured);
        }
      },
      {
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
      },
    );
  });

  it("calls the operation with the user and context.mcp", async () => {
    const operationSpy = vi.fn(async () => ({ ok: true }));
    await withTestApp(
      async (app) => {
        const { callTool } = await app.connectAs("u1");
        await callTool("inspect", { n: 1 });
        expect(operationSpy).toHaveBeenCalledWith(
          { n: 1 },
          {
            user: { id: "u1", username: "alice" },
            mcp: {
              connection: {
                id: expect.any(String),
                clientId: CLIENT_ID,
                clientName: "Test Client",
              },
            },
          },
        );
      },
      {
        tools: [
          defineMcpTool({
            name: "inspect",
            description: "Returns what the operation saw.",
            input: z.object({ n: z.number() }),
            operation: operationSpy,
          }),
        ],
      },
    );
  });

  it("applies input transforms once", async () => {
    const operationSpy = vi.fn(async () => ({}));
    await withTestApp(
      async (app) => {
        const { callTool } = await app.connectAs("u1");
        await callTool("shout", { text: "hi" });
        expect(operationSpy).toHaveBeenCalledWith(
          { text: "hi!" },
          expect.anything(),
        );
      },
      {
        tools: [
          defineMcpTool({
            name: "shout",
            description: "Adds an exclamation mark.",
            input: z.object({
              text: z.string().transform((value) => `${value}!`),
            }),
            operation: operationSpy,
          }),
        ],
      },
    );
  });

  it("sends the result as JSON, the same value in structured and text content", async () => {
    await withTestApp(
      async (app) => {
        const { callTool } = await app.connectAs("u1");
        const result = await callTool("dated");
        expect(result.structuredContent).toEqual({
          at: "1970-01-01T00:00:00.000Z",
        });
        expect(result.content).toEqual([
          { type: "text", text: JSON.stringify(result.structuredContent) },
        ]);
      },
      {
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
      },
    );
  });

  it("says a tool ran when its result doesn't match the output schema", async () => {
    await withTestApp(
      async (app) => {
        const { callTool } = await app.connectAs("u1");
        const result = await callTool("wrong");
        expect(result.isError).toBe(true);
        expect(JSON.stringify(result.content)).toContain(
          "Do not call it again",
        );
      },
      {
        tools: [
          defineMcpTool({
            name: "wrong",
            description: "Returns the wrong shape.",
            input: z.object({}),
            output: z.object({ id: z.string() }),
            operation: async () => ({ id: 1 }) as unknown as { id: string },
          }),
        ],
      },
    );
  });

  it("refuses schemas that can't be sent as JSON, naming the tool", async () => {
    const runWithTool = (input: z.ZodObject, output?: z.ZodType) =>
      withTestApp(async () => {}, {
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

    await expect(runWithTool(z.object({ at: z.date() }))).rejects.toThrow(
      /MCP tool "bad": its input schema can't be sent as JSON \(Date cannot be represented/,
    );
    await expect(
      runWithTool(
        z.object({}),
        z.object({ count: z.string().transform(Number) }),
      ),
    ).rejects.toThrow(/its output schema can't be sent as JSON/);

    await expect(
      runWithTool(z.object({ at: z.iso.datetime() })),
    ).resolves.toBeUndefined();
  });

  it("whoami reports the user", async () => {
    await withTestApp(async (app) => {
      const { callTool } = await app.connectAs("u1");
      expect((await callTool("whoami")).structuredContent).toEqual({
        user: { id: "u1", username: "alice" },
        client: {
          id: CLIENT_ID,
          name: "Test Client",
        },
      });
    });
  });

  it("can turn whoami off", async () => {
    await withTestApp(
      async (app) => {
        const { toolNames } = await app.connectAs("u1");
        expect(await toolNames()).not.toContain("whoami");
      },
      { whoamiTool: false },
    );
  });

  it("maps errors to codes with next steps, and hides internal details", async () => {
    await withTestApp(async (app) => {
      const { callTool } = await app.connectAs("u1");
      const notFound = await callTool("delete_note", { id: "404" });
      expect(notFound.isError).toBe(true);
      expect(notFound.content).toEqual([
        {
          type: "text",
          text: "not_found: Note 404 not found. Use list_notes to find valid IDs.",
        },
      ]);

      expect((await callTool("explode", { kind: "tool" })).content).toEqual([
        {
          type: "text",
          text: "conflict: Already exploded. Try something else.",
        },
      ]);
      const internal = await callTool("explode", { kind: "internal" });
      expect(JSON.stringify(internal.content)).not.toContain("hunter2");
      expect(JSON.stringify(internal.content)).toContain("internal:");
    });
  });

  it("rejects invalid input before the handler runs", async () => {
    await withTestApp(async (app) => {
      const { callTool } = await app.connectAs("u1");
      const result = await callTool("create_note", { text: "" });
      expect(result.isError).toBe(true);
      expect(app.notes).toEqual([]);
    });
  });

  it("accepts operations with a wider return type when output validates at runtime", async () => {
    type WaspPayload =
      | string
      | number
      | boolean
      | null
      | Record<string, unknown>;
    const waspOperation = async (
      _args: unknown,
      _context: unknown,
    ): Promise<WaspPayload> => ({ id: "1", extra: "stripped" });

    await withTestApp(
      async (app) => {
        const { callTool } = await app.connectAs("u1");
        const result = await callTool("payload_tool");
        expect(result.structuredContent).toEqual({ id: "1" });
      },
      {
        tools: [
          defineMcpTool({
            name: "payload_tool",
            description: "Returns a generic Wasp payload.",
            input: z.object({}),
            output: z.object({ id: z.string() }),
            operation: waspOperation,
          }),
        ],
      },
    );
  });
});
