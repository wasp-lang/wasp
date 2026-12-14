// Fetching a client's metadata document means making an HTTP request to a URL
// chosen by whoever starts an OAuth flow. These guards stop that request from
// reaching internal services (SSRF): the address is checked after DNS
// resolution, at connect time, so DNS rebinding can't slip past.
import http from "node:http";
import https from "node:https";
import {
  RequestFilteringHttpAgent,
  RequestFilteringHttpsAgent,
  type RequestFilteringAgentOptions,
} from "request-filtering-agent";

export class SsrfError extends Error {
  constructor(message: string) {
    super(message);
    this.name = "SsrfError";
  }
}

const LOOPBACK_HOSTNAMES = new Set(["localhost", "127.0.0.1", "[::1]", "::1"]);

export const isLoopbackHost = (hostname: string): boolean =>
  LOOPBACK_HOSTNAMES.has(hostname);

/** Public addresses only. Loopback too when the local-dev exception applies. */
function addressFilter(allowLoopback: boolean): RequestFilteringAgentOptions {
  if (!allowLoopback) return {};
  return {
    allowPrivateIPAddress: true,
    filter: (_address, { range }) =>
      range === "unicast" || range === "loopback",
  };
}

export type GuardedFetchOptions = {
  timeoutMs?: number;
  maxBytes?: number;
  allowLoopback?: boolean;
};

/**
 * GET a JSON document with SSRF guards: private, loopback and link-local
 * addresses rejected at connect time, 5s timeout, 64 KB body limit, no redirects.
 */
export function fetchJsonGuarded(
  url: URL,
  opts: GuardedFetchOptions = {},
): Promise<unknown> {
  const {
    timeoutMs = 5000,
    maxBytes = 64 * 1024,
    allowLoopback = false,
  } = opts;
  if (url.protocol !== "https:" && url.protocol !== "http:")
    return Promise.reject(new SsrfError("Only http(s) URLs can be fetched."));
  const isHttps = url.protocol === "https:";
  const client = isHttps ? https : http;
  const agentOptions = addressFilter(allowLoopback);
  const agent = isHttps
    ? new RequestFilteringHttpsAgent(agentOptions)
    : new RequestFilteringHttpAgent(agentOptions);

  return new Promise((resolve, reject) => {
    const req = client.request(
      url,
      {
        method: "GET",
        headers: {
          Accept: "application/json",
          "User-Agent": "Wasp-MCP-CIMD/1.0",
        },
        agent,
        timeout: timeoutMs,
      },
      (res) => {
        if (res.statusCode && res.statusCode >= 300 && res.statusCode < 400) {
          res.resume();
          return reject(
            new SsrfError(
              "The client metadata URL redirected; redirects aren't followed.",
            ),
          );
        }
        if (res.statusCode !== 200) {
          res.resume();
          return reject(
            new SsrfError(
              `The client metadata URL returned HTTP ${res.statusCode}.`,
            ),
          );
        }
        let size = 0;
        const chunks: Buffer[] = [];
        res.on("data", (chunk: Buffer) => {
          size += chunk.length;
          if (size > maxBytes) {
            req.destroy();
            reject(
              new SsrfError(
                `The client metadata document is larger than ${maxBytes / 1024} KB.`,
              ),
            );
            return;
          }
          chunks.push(chunk);
        });
        res.on("end", () => {
          try {
            resolve(JSON.parse(Buffer.concat(chunks).toString("utf8")));
          } catch {
            reject(
              new SsrfError("The client metadata document isn't valid JSON."),
            );
          }
        });
        res.on("error", reject);
      },
    );
    const timer = setTimeout(
      () =>
        req.destroy(
          new SsrfError("Timed out fetching the client metadata document."),
        ),
      timeoutMs,
    );
    req.on("close", () => clearTimeout(timer));
    req.on("timeout", () =>
      req.destroy(
        new SsrfError("Timed out fetching the client metadata document."),
      ),
    );
    req.on("error", reject);
    req.end();
  });
}
