{{={= =}=}}

import http from 'http'
import { Server, Socket } from 'socket.io'
import type { ServerType } from 'wasp/server/webSocket'

import { config, prisma } from 'wasp/server'
import { reportUnexpectedServerError } from "wasp/server/errors";

{=# isAuthEnabled =}
import { getSessionAndUserFromSessionId } from 'wasp/server/auth/session'
import { type AuthUser, makeAuthUserIfPossible } from 'wasp/auth/user'
{=/ isAuthEnabled =}

{=& userWebSocketFn.importStatement =}

// Initializes the WebSocket server and invokes the user's WebSocket function.
export async function init(server: http.Server): Promise<void> {
  // TODO: In the future, we can consider allowing a clustering option.
  // Ref: https://github.com/wasp-lang/wasp/issues/1228

  // TODO: Uncomment the type annotation once we make sure that the types between different packages are aligned.
  // Ref: https://github.com/wasp-lang/wasp/issues/2726
  const io /* : ServerType */ = new Server(server, {
    cors: {
      origin: config.frontendUrl,
    }
  })

  {=# isAuthEnabled =}
  io.use(addUserToSocketData)
  // `io.use` only applies to the default namespace.
  io.on('new_namespace', (namespace) => namespace.use(addUserToSocketData))
  {=/ isAuthEnabled =}

  const context = {
    entities: {
      {=# allEntities =}
      {= name =}: prisma.{= prismaIdentifier =},
      {=/ allEntities =}
    }
  }

  await ({= userWebSocketFn.importIdentifier =} as any)(io, context)
}

{=# isAuthEnabled =}
async function addUserToSocketData(socket: Socket, next: (err?: Error) => void) {
  socket.data = {
    ...socket.data,
    // In dynamic namespaces, the app's middleware runs first and can set the user.
    user: socket.data.user ?? (await getSocketUser(socket)),
  }
  next()
}

async function getSocketUser(socket: Socket): Promise<AuthUser | null> {
  const sessionId = socket.handshake.auth.sessionId
  if (!sessionId) {
    return null
  }

  try {
    const sessionAndUser = await getSessionAndUserFromSessionId(sessionId)
    return sessionAndUser ? makeAuthUserIfPossible(sessionAndUser.user) : null
  } catch (error: unknown) {
    void reportUnexpectedServerError(error, { source: "webSocket" });
    return null
  }
}
{=/ isAuthEnabled =}
