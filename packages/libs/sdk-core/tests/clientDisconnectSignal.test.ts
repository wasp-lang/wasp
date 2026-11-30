import http from "node:http";
import type { AddressInfo } from "node:net";
import { afterEach, describe, expect, it } from "vitest";
import { createClientDisconnectSignal } from "../src/node/http/handlers";

describe("createClientDisconnectSignal", () => {
  let server: http.Server | undefined;

  afterEach(() => {
    server?.closeAllConnections();
    server?.close();
    server = undefined;
  });

  function startServer(
    handler: (res: http.ServerResponse) => void,
  ): Promise<string> {
    server = http.createServer((req, res) => {
      // Read the body like `express.json()` does, so the request's own
      // "close" event fires before the handler runs.
      req.resume();
      req.on("end", () => handler(res));
    });
    return new Promise((resolve) => {
      server!.listen(0, () => {
        const { port } = server!.address() as AddressInfo;
        resolve(`http://localhost:${port}/`);
      });
    });
  }

  it("aborts when the client disconnects mid-request", async () => {
    const { promise: signalReady, resolve: onSignal } =
      Promise.withResolvers<AbortSignal>();
    const url = await startServer((res) => {
      onSignal(createClientDisconnectSignal(res));
    });

    const clientController = new AbortController();
    const request = fetch(url, {
      method: "POST",
      body: JSON.stringify({ some: "payload" }),
      signal: clientController.signal,
    }).catch(() => {});

    const signal = await signalReady;
    expect(signal.aborted).toBe(false);

    clientController.abort();
    await request;
    await waitForAbort(signal);

    expect(signal.aborted).toBe(true);
    expect(signal.reason).toBeInstanceOf(DOMException);
    expect(signal.reason.name).toBe("AbortError");
  });

  it("aborts right away when the client is already gone", async () => {
    const { promise: signalReady, resolve: onSignal } =
      Promise.withResolvers<AbortSignal>();
    const url = await startServer((res) => {
      res.once("close", () => onSignal(createClientDisconnectSignal(res)));
    });

    const clientController = new AbortController();
    const request = fetch(url, { signal: clientController.signal }).catch(
      () => {},
    );
    // Give the request time to reach the server before dropping it.
    await new Promise((resolve) => setTimeout(resolve, 50));
    clientController.abort();
    await request;

    const signal = await signalReady;
    expect(signal.aborted).toBe(true);
  });

  it("does not abort when the response is sent", async () => {
    const { promise: signalClosed, resolve: onClose } =
      Promise.withResolvers<AbortSignal>();
    const url = await startServer((res) => {
      const signal = createClientDisconnectSignal(res);
      res.once("close", () => onClose(signal));
      res.end("ok");
    });

    const response = await fetch(url, { method: "POST", body: "{}" });
    expect(await response.text()).toBe("ok");

    const signal = await signalClosed;
    expect(signal.aborted).toBe(false);
  });
});

function waitForAbort(signal: AbortSignal): Promise<void> {
  if (signal.aborted) return Promise.resolve();
  return new Promise((resolve) =>
    signal.addEventListener("abort", () => resolve(), { once: true }),
  );
}
