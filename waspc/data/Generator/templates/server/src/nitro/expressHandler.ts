{{={= =}=}}
import { defineHandler, fromNodeHandler } from 'nitro/h3'

import {
  isPageRequest,
  {=# webSocketPath =}
  isPathUnder,
  webSocketPath,
  {=/ webSocketPath =}
} from './routes.js'
import { getRunningServer } from './runningServer.js'

/**
 * Runs for every request, before Nitro's routes. If Express has no route for
 * the request, Nitro continues with its own.
 */
export default defineHandler(async (event) => {
  // WebSocket connections don't have a response.
  if (!event.runtime?.node?.res) {
    return undefined
  }
  {=# webSocketPath =}
  // An API that matches all paths would otherwise handle Socket.IO's requests.
  if (isPathUnder(event.url.pathname, webSocketPath)) {
    return undefined
  }
  {=/ webSocketPath =}

  const server = await getRunningServer().catch(() => undefined)
  if (!server) {
    // The error is already in the logs. We can still show the app's pages, but
    // API calls shouldn't get one.
    const acceptsHtml = event.req.headers.get('accept')?.includes('text/html')
    return acceptsHtml && isPageRequest(event.req)
      ? undefined
      : Response.json(
          { message: "The server couldn't start. Check its logs for details." },
          { status: 500 },
        )
  }

  return fromNodeHandler((req, res, next) =>
    server.handleRequest(req as any, res as any, (error?: unknown) => {
      // Express also adds it when it doesn't handle the request.
      res.removeHeader('X-Powered-By')
      next(error as Error | undefined)
    }),
  )(event)
})
