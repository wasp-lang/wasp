import type { Request } from "express";

const REDIRECT_MARKER_PARAM = "wasp-main-address";

/**
 * The cookies we set when an OAuth login starts must come back when it ends,
 * and it always ends on the app's main address. If the login starts on another
 * address of the app (e.g. `www.`), this returns where it should start instead.
 *
 * Some proxies don't tell us the address the user visited, so we redirect only
 * once, to never do it in a loop.
 */
export function getOAuthLoginUrlOnMainAddress(
  req: Request,
  mainLoginUrl: URL,
): URL | undefined {
  const isOnMainAddress = getVisitedHost(req) === mainLoginUrl.host;
  if (isOnMainAddress || REDIRECT_MARKER_PARAM in req.query) {
    return undefined;
  }

  const url = new URL(mainLoginUrl);
  url.search = new URL(req.originalUrl, mainLoginUrl).search;
  url.searchParams.set(REDIRECT_MARKER_PARAM, "1");
  return url;
}

function getVisitedHost(req: Request): string | undefined {
  const forwardedHost = req.get("x-forwarded-host")?.split(",")[0]?.trim();
  return forwardedHost || req.get("host");
}
