import { HttpError } from "@wasp/lib-sdk-core";
import { z } from "zod";
import { makeClientId, type ClientId } from "../ids";
import type { McpRuntimeBase } from "../runtime";
import { fetchJsonGuarded, isLoopbackHost, SsrfError } from "./ssrf";

export type ClientMetadata = {
  clientId: ClientId;
  clientName: string;
  clientHost: string;
  redirectUris: URL[];
};

export async function resolveClient(
  runtime: McpRuntimeBase,
  rawClientId: string,
): Promise<ClientMetadata> {
  const allowLoopback = runtime.allowLoopbackClients;
  const url = parseClientIdUrl(rawClientId, allowLoopback);
  const clientId = makeClientId(rawClientId);

  const cached = runtime.clientMetadataCache.get(clientId);
  if (cached) {
    return cached;
  }

  const fetchDocument =
    runtime.fetchClientMetadata ??
    ((targetUrl: URL) => fetchJsonGuarded(targetUrl, { allowLoopback }));

  let document: unknown;
  try {
    document = await fetchDocument(url);
  } catch (e) {
    if (e instanceof SsrfError) {
      throw new HttpError(400, e.message);
    }
    const message = e instanceof Error ? e.message : String(e);
    throw new HttpError(
      400,
      `Couldn't fetch the client metadata document: ${message}`,
    );
  }

  const metadata = validateMetadataDocument(clientId, url, document);
  runtime.clientMetadataCache.set(clientId, metadata);
  return metadata;
}

export function extractClientHost(url: string): string {
  try {
    return new URL(url).hostname;
  } catch {
    return url;
  }
}

export function doesRedirectUriMatch(
  requestedUri: string,
  registeredUris: URL[],
): boolean {
  let requestedUrl: URL;
  try {
    requestedUrl = new URL(requestedUri);
  } catch {
    return false;
  }

  if (
    registeredUris.some(
      (registeredUrl) => registeredUrl.href === requestedUrl.href,
    )
  ) {
    return true;
  }

  // Per OAuth RFC 8252 section 7.3, loopback redirect URIs match on any port.
  if (
    requestedUrl.protocol !== "http:" ||
    !isLoopbackHost(requestedUrl.hostname)
  ) {
    return false;
  }

  return registeredUris.some(
    (registeredUrl) =>
      registeredUrl.protocol === "http:" &&
      registeredUrl.hostname === requestedUrl.hostname &&
      registeredUrl.pathname === requestedUrl.pathname &&
      registeredUrl.search === requestedUrl.search,
  );
}

function parseClientIdUrl(clientId: string, allowLoopback: boolean): URL {
  let url: URL;
  try {
    url = new URL(clientId);
  } catch {
    throw new HttpError(
      400,
      "client_id must be a URL pointing to the client's metadata document.",
    );
  }

  const isLoopback = isLoopbackHost(url.hostname);
  if (isLoopback && !allowLoopback) {
    throw new HttpError(400, "client_id can't point at localhost.");
  }
  const isAllowedProtocol =
    url.protocol === "https:" || (url.protocol === "http:" && isLoopback);
  if (!isAllowedProtocol) {
    throw new HttpError(400, "client_id must be an https:// URL.");
  }
  if (url.pathname === "/" || url.pathname === "") {
    throw new HttpError(400, "client_id URL must include a path.");
  }
  if (url.hash || url.username || url.password) {
    throw new HttpError(
      400,
      "client_id URL must not contain credentials or a fragment.",
    );
  }
  return url;
}

function createClientMetadataDocumentSchema(clientId: ClientId) {
  return z.object({
    client_id: z.literal(clientId),
    redirect_uris: z.array(z.string()).min(1),
    client_name: z
      .string()
      .trim()
      .min(1)
      .transform((name) => name.slice(0, 100))
      .optional()
      .catch(undefined),
  });
}

function validateMetadataDocument(
  clientId: ClientId,
  clientUrl: URL,
  document: unknown,
): ClientMetadata {
  if (!document || typeof document !== "object" || Array.isArray(document)) {
    throw new HttpError(
      400,
      "The client metadata document must be a JSON object.",
    );
  }

  const parsed =
    createClientMetadataDocumentSchema(clientId).safeParse(document);
  if (!parsed.success) {
    const failedField = parsed.error.issues[0]?.path[0];
    if (failedField === "client_id") {
      throw new HttpError(
        400,
        "The client metadata document's client_id doesn't match the URL it was fetched from.",
      );
    }
    if (failedField === "redirect_uris") {
      throw new HttpError(
        400,
        "The client metadata document must list at least one redirect_uris entry.",
      );
    }
    throw new HttpError(400, "The client metadata document is invalid.");
  }

  const redirectUris = parsed.data.redirect_uris.map(parseRedirectUri);
  const clientHost = clientUrl.hostname;

  return {
    clientId,
    clientName: parsed.data.client_name ?? clientHost,
    clientHost,
    redirectUris,
  };
}

function parseRedirectUri(uri: string): URL {
  let parsedUrl: URL;
  try {
    parsedUrl = new URL(uri);
  } catch {
    throw new HttpError(400, `Invalid redirect URI in client metadata: ${uri}`);
  }
  if (parsedUrl.hash) {
    throw new HttpError(400, "Redirect URIs must not contain a fragment.");
  }
  // Reject non-http(s) schemes such as javascript: because the consent page redirects the browser here.
  const isAllowedProtocol =
    parsedUrl.protocol === "https:" ||
    (parsedUrl.protocol === "http:" && isLoopbackHost(parsedUrl.hostname));
  if (!isAllowedProtocol) {
    throw new HttpError(
      400,
      `Redirect URIs must use https (or http on localhost): ${uri}`,
    );
  }
  return parsedUrl;
}
