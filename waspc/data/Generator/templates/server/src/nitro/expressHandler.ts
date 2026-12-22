{{={= =}=}}
import { defineHandler, fromNodeHandler } from 'nitro/h3'

{=# webSocketPath =}
import { isPathUnder, webSocketPath } from './routes.js'
{=/ webSocketPath =}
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

  // If the server couldn't start, Nitro shows the error like any other.
  const server = await getRunningServer()

  return fromNodeHandler((req, res, next) =>
    server.handleRequest(req as any, res as any, (error?: unknown) => {
      // Express also adds it when it doesn't handle the request.
      res.removeHeader('X-Powered-By')
      next(error as Error | undefined)
    }),
  )(event)
})
