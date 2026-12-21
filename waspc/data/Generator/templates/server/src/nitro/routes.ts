{{={= =}=}}
/** The path the app is served from, without a trailing slash. */
export const basePath = {=& basePath =}

/** All Wasp's own routes, and nothing else, start with it. */
export const waspApiPath = {=& waspApiPath =}

{=# webSocketPath =}
export const webSocketPath = {=& webSocketPath =}

{=/ webSocketPath =}
/**
 * We only answer page requests with the app's page. Anything else would get
 * HTML with a successful status, e.g. a request to a mistyped operation.
 */
export function isPageRequest(request: Request): boolean {
  const { pathname } = new URL(request.url)
  return (
    (request.method === 'GET' || request.method === 'HEAD') &&
    {=# isOldHealthCheckPathFree =}
    // Older Wasp versions had their health check there. A page would make old
    // health checks always pass.
    pathname !== `${basePath}/up` &&
    {=/ isOldHealthCheckPathFree =}
    !isPathUnder(pathname, waspApiPath)
  )
}

export function isPathUnder(pathname: string, parentPath: string): boolean {
  return pathname === parentPath || pathname.startsWith(`${parentPath}/`)
}

export function makeNotFoundResponse(): Response {
  return Response.json({ message: 'Not Found' }, { status: 404 })
}
