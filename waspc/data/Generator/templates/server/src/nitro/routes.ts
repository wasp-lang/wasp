{{={= =}=}}
/** The path the app is served from, without a trailing slash. */
export const basePath = {=& basePath =}

/**
 * Wasp's own routes, under the app's base path. Wasp owns everything under
 * them, too.
 */
export const waspRoutePaths = [
  {=# waspRoutePaths =}
  {=& . =},
  {=/ waspRoutePaths =}
]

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
    !waspRoutePaths.some((waspRoutePath) => isPathUnder(pathname, waspRoutePath))
  )
}

export function isPathUnder(pathname: string, parentPath: string): boolean {
  return pathname === parentPath || pathname.startsWith(`${parentPath}/`)
}

export function makeNotFoundResponse(): Response {
  return Response.json({ message: 'Not Found' }, { status: 404 })
}
