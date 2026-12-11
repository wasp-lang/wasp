import { createServer, type Server } from "node:http";
import type { AddressInfo } from "node:net";
import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { fetchJsonGuarded } from "../src/node/oauth/ssrf";

describe("fetchJsonGuarded", () => {
  let server: Server;
  let localUrl: URL;

  beforeAll(async () => {
    server = createServer((_req, res) => {
      res.setHeader("content-type", "application/json");
      res.end(JSON.stringify({ ok: true }));
    });
    await new Promise<void>((resolve) =>
      server.listen(0, "127.0.0.1", resolve),
    );
    localUrl = new URL(
      `http://127.0.0.1:${(server.address() as AddressInfo).port}/client.json`,
    );
  });

  afterAll(() => {
    server.close();
  });

  it("refuses loopback addresses", async () => {
    await expect(fetchJsonGuarded(localUrl)).rejects.toThrow(/not allowed/);
  });

  it("allows loopback addresses in development", async () => {
    await expect(
      fetchJsonGuarded(localUrl, { allowLoopback: true }),
    ).resolves.toEqual({ ok: true });
  });

  it("refuses private addresses, even in development", async () => {
    for (const host of ["10.0.0.1", "169.254.169.254", "[fc00::1]"]) {
      await expect(
        fetchJsonGuarded(new URL(`http://${host}/client.json`), {
          allowLoopback: true,
        }),
      ).rejects.toThrow(/not allowed/);
    }
  });
});
