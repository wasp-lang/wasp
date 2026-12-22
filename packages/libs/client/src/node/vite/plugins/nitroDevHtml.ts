import type { ServerResponse } from "node:http";
import type { Plugin } from "vite";

/** Set by the server on the pages it renders in development. */
const PAGE_HEADER_NAME = "x-wasp-dev-page";

/**
 * Nitro doesn't know about Vite's `transformIndexHtml` hooks. In development,
 * pages need them to load Vite's client, React Refresh, and whatever else the
 * user's plugins add.
 */
export function nitroDevHtml(): Plugin {
  return {
    name: "wasp:nitro-dev-html",
    apply: "serve",
    configureServer(server) {
      server.middlewares.use((req, res, next) => {
        const url = req.originalUrl ?? req.url ?? "/";
        transformPageResponse(res, (html) =>
          server.transformIndexHtml(url, html),
        );
        next();
      });
    },
  };
}

/**
 * Buffers the response if it is a page, and sends the transformed HTML when it
 * ends. Other responses aren't affected.
 */
function transformPageResponse(
  res: ServerResponse,
  transformHtml: (html: string) => Promise<string>,
): void {
  const original = {
    writeHead: res.writeHead,
    write: res.write,
    end: res.end,
  };
  const chunks: Buffer[] = [];

  res.writeHead = function (
    statusCode: number,
    ...args: unknown[]
  ): ServerResponse {
    const headers = args.at(-1);
    if (!Array.isArray(headers) || !hasRawHeader(headers, PAGE_HEADER_NAME)) {
      res.writeHead = original.writeHead;
      return Reflect.apply(original.writeHead, res, [statusCode, ...args]);
    }

    res.write = ((chunk: string | Uint8Array) => {
      chunks.push(Buffer.from(chunk as Uint8Array));
      return true;
    }) as typeof res.write;

    res.end = ((chunk?: unknown) => {
      if (typeof chunk === "string" || chunk instanceof Uint8Array) {
        chunks.push(Buffer.from(chunk as Uint8Array));
      }
      Object.assign(res, original);
      void sendTransformedPage(statusCode, headers);
      return res;
    }) as typeof res.end;

    return res;
  } as typeof res.writeHead;

  async function sendTransformedPage(
    statusCode: number,
    rawHeaders: unknown[],
  ): Promise<void> {
    const html = Buffer.concat(chunks).toString("utf-8");
    try {
      const transformedHtml = html === "" ? html : await transformHtml(html);
      for (let i = 0; i < rawHeaders.length; i += 2) {
        const name = String(rawHeaders[i]).toLowerCase();
        if (name !== PAGE_HEADER_NAME && name !== "content-length") {
          res.appendHeader(name, String(rawHeaders[i + 1]));
        }
      }
      res.statusCode = statusCode;
      res.end(transformedHtml);
    } catch (error) {
      console.error(error);
      res.statusCode = 500;
      res.end("Wasp couldn't transform the page. Check the logs for details.");
    }
  }
}

/** Raw headers are a flat list: `[name1, value1, name2, value2]`. */
function hasRawHeader(rawHeaders: unknown[], headerName: string): boolean {
  return rawHeaders.some(
    (value, i) => i % 2 === 0 && String(value).toLowerCase() === headerName,
  );
}
