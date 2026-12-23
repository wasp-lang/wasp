import http, { type ClientRequest, type IncomingMessage } from "node:http";
import https from "node:https";
import {
  RequestFilteringHttpAgent,
  RequestFilteringHttpsAgent,
  type RequestFilteringAgentOptions,
} from "request-filtering-agent";
import { SECOND_MS } from "../time";

export class SsrfError extends Error {
  constructor(message: string) {
    super(message);
    this.name = "SsrfError";
  }
}

export type GuardedFetchOptions = {
  allowLoopback?: boolean;
};

const FETCH_TIMEOUT_MS = 5 * SECOND_MS;
const MAX_RESPONSE_BYTES = 64 * 1024;

export function fetchJsonGuarded(
  url: URL,
  options: GuardedFetchOptions = {},
): Promise<unknown> {
  const allowLoopback = options.allowLoopback ?? false;

  if (url.protocol !== "https:" && url.protocol !== "http:") {
    return Promise.reject(new SsrfError("Only http(s) URLs can be fetched."));
  }

  const isHttps = url.protocol === "https:";
  const client = isHttps ? https : http;
  const agent = createFilteringAgent(isHttps, allowLoopback);

  return new Promise((resolve, reject) => {
    const request = client.request(
      url,
      {
        method: "GET",
        headers: {
          Accept: "application/json",
          "User-Agent": "Wasp-MCP-CIMD/1.0",
        },
        agent,
        timeout: FETCH_TIMEOUT_MS,
      },
      (response) => {
        readJsonResponse(request, response).then(resolve, reject);
      },
    );

    attachTimeoutGuard(request, FETCH_TIMEOUT_MS);
    request.on("error", reject);
    request.end();
  });
}

const LOOPBACK_HOSTNAMES = new Set(["localhost", "127.0.0.1", "[::1]", "::1"]);

export function isLoopbackHost(hostname: string): boolean {
  return LOOPBACK_HOSTNAMES.has(hostname);
}

// Check resolved IPs at connect time to prevent SSRF and DNS rebinding attacks.
function createFilteringAgent(
  isHttps: boolean,
  allowLoopback: boolean,
): http.Agent {
  const agentOptions: RequestFilteringAgentOptions = allowLoopback
    ? {
        allowPrivateIPAddress: true,
        filter: (_address, { range }) =>
          range === "unicast" || range === "loopback",
      }
    : {};
  return isHttps
    ? new RequestFilteringHttpsAgent(agentOptions)
    : new RequestFilteringHttpAgent(agentOptions);
}

async function readJsonResponse(
  request: ClientRequest,
  response: IncomingMessage,
): Promise<unknown> {
  assertOkResponse(response);
  const rawBody = await readBoundedBody(request, response, MAX_RESPONSE_BYTES);
  try {
    return JSON.parse(rawBody);
  } catch {
    throw new SsrfError("The client metadata document isn't valid JSON.");
  }
}

function assertOkResponse(response: IncomingMessage): void {
  const statusCode = response.statusCode ?? 0;
  if (statusCode >= 300 && statusCode < 400) {
    response.resume();
    throw new SsrfError(
      "The client metadata URL redirected. Redirects are not followed.",
    );
  }
  if (statusCode !== 200) {
    response.resume();
    throw new SsrfError(
      `The client metadata URL returned HTTP ${response.statusCode}.`,
    );
  }
}

function readBoundedBody(
  request: ClientRequest,
  response: IncomingMessage,
  maxBytes: number,
): Promise<string> {
  return new Promise((resolve, reject) => {
    let totalBytes = 0;
    const chunks: Buffer[] = [];

    response.on("data", (chunk: Buffer) => {
      totalBytes += chunk.length;
      if (totalBytes > maxBytes) {
        request.destroy();
        reject(
          new SsrfError(
            `The client metadata document is larger than ${maxBytes / 1024} KB.`,
          ),
        );
        return;
      }
      chunks.push(chunk);
    });

    response.on("end", () => {
      resolve(Buffer.concat(chunks).toString("utf8"));
    });

    response.on("error", reject);
  });
}

function attachTimeoutGuard(request: ClientRequest, timeoutMs: number): void {
  const destroyWithTimeout = () => {
    request.destroy(
      new SsrfError("Timed out fetching the client metadata document."),
    );
  };
  const timer = setTimeout(destroyWithTimeout, timeoutMs);
  request.on("close", () => clearTimeout(timer));
  request.on("timeout", destroyWithTimeout);
}
