import { HttpError } from "@wasp/lib-sdk-core";
import { z } from "zod";
import { asClientId, type ClientId } from "../ids";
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
  const clientId = asClientId(rawClientId);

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

// Per OAuth RFC 8252 section 7.3, loopback redirect URIs match on any port.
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
  if (url.protocol !== "https:" && !(url.protocol === "http:" && isLoopback)) {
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

const clientMetadataDocumentSchema = z.object({
  client_id: z.string(),
  redirect_uris: z.array(z.string()).min(1),
  client_name: z.unknown().optional(),
});

function validateMetadataDocument(
  clientId: ClientId,
  clientUrl: URL,
  document: unknown,
): ClientMetadata {
  if (!document || typeof document !== "object") {
    throw new HttpError(
      400,
      "The client metadata document must be a JSON object.",
    );
  }

  const parsed = clientMetadataDocumentSchema.safeParse(document);
  if (!parsed.success) {
    const rawDocument = document as Record<string, unknown>;
    if (rawDocument.client_id !== clientId) {
      throw new HttpError(
        400,
        "The client metadata document's client_id doesn't match the URL it was fetched from.",
      );
    }
    throw new HttpError(
      400,
      "The client metadata document must list at least one redirect_uris entry.",
    );
  }

  if (parsed.data.client_id !== clientId) {
    throw new HttpError(
      400,
      "The client metadata document's client_id doesn't match the URL it was fetched from.",
    );
  }

  const redirectUris = parsed.data.redirect_uris.map(parseRedirectUri);

  const clientHost = clientUrl.hostname;
  const rawName = parsed.data.client_name;
  const clientName =
    typeof rawName === "string" && rawName.trim().length > 0
      ? rawName.trim().slice(0, 100)
      : clientHost;

  return {
    clientId,
    clientName,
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
