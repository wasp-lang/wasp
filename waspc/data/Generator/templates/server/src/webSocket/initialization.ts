{{={= =}=}}

import http from 'http'
import { Server, Socket } from 'socket.io'
import type { ServerType } from 'wasp/server/webSocket'

import { config, prisma } from 'wasp/server'
import { reportUnexpectedServerError } from "wasp/server/errors";

{=# isAuthEnabled =}
import { getSessionAndUserFromSessionId } from 'wasp/server/auth/session'
import { makeAuthUserIfPossible } from 'wasp/auth/user'
{=/ isAuthEnabled =}

{=& userWebSocketFn.importStatement =}

import { webSocketPath } from '../nitro/routes.js'

// Initializes the WebSocket server and invokes the user's WebSocket function.
export async function init(server: http.Server): Promise<{ stop: () => Promise<void> }> {
  // TODO: In the future, we can consider allowing a clustering option.
  // Ref: https://github.com/wasp-lang/wasp/issues/1228

  // TODO: Uncomment the type annotation once we make sure that the types between different packages are aligned.
  // Ref: https://github.com/wasp-lang/wasp/issues/2726
  const io /* : ServerType */ = new Server(server, {
    path: webSocketPath,
    cors: {
      origin: config.frontendUrl,
    }
  })

  {=# isAuthEnabled =}
  io.use(addUserToSocketDataIfAuthenticated)
  {=/ isAuthEnabled =}

  const context = {
    entities: {
      {=# allEntities =}
      {= name =}: prisma.{= prismaIdentifier =},
      {=/ allEntities =}
    }
  }

  await ({= userWebSocketFn.importIdentifier =} as any)(io, context)

  return {
    // Also disconnects the clients. They connect again on their own, e.g. to
    // the server that runs the changed code in development.
    stop: () => io.close(),
  }
}

{=# isAuthEnabled =}
async function addUserToSocketDataIfAuthenticated(socket: Socket, next: (err?: Error) => void) {
  const sessionId = socket.handshake.auth.sessionId
  if (sessionId) {
    try {
      const sessionAndUser = await getSessionAndUserFromSessionId(sessionId)
      const user = sessionAndUser ? makeAuthUserIfPossible(sessionAndUser.user) : null
      socket.data = {
        ...socket.data,
        user,
      }
    } catch (error: unknown) {
      void reportUnexpectedServerError(error, { source: "webSocket" });
    }
  }
  next()
}
{=/ isAuthEnabled =}
