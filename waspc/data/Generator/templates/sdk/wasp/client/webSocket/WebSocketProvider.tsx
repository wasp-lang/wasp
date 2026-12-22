{{={= =}=}}
import { createContext, useState, useEffect, type Context, type ReactNode } from 'react'
import { io, type Socket } from 'socket.io-client'
import { apiEventsEmitter } from '@wasp/lib-client'
import { stripTrailingSlash } from '@wasp/lib-sdk-core'

import { getSessionId } from '../../api/index.js'

import type { ClientToServerEvents, ServerToClientEvents } from '../../server/webSocket/index.js';

export type WebSocketContextValue = {
  socket: typeof socket
  isConnected: boolean
}

// PRIVATE API
// TODO: In the future, it would be nice if users could pass more
// options to `io`, likely via some `configFn`.
export const socket: Socket<ServerToClientEvents, ClientToServerEvents> = io(
  // Socket.IO treats the path in this URL as the name of a namespace, so the
  // path of the server goes in `path`.
  typeof window === 'undefined' ? '' : window.location.origin,
  {
    path: stripTrailingSlash(import.meta.env.BASE_URL) + '{= webSocketPath =}',
    transports: ['websocket'],
    autoConnect: {= autoConnect =} && !import.meta.env.SSR,
  }
)

function setAuthToken() {
  // NOTE: When we figure out how `auth: true` works for Operations, we should
  // mirror that behavior here for WebSockets. Ref: https://github.com/wasp-lang/wasp/issues/1133
  socket.auth = {
    sessionId: getSessionId()
  }
}

function refreshAuthToken() {
  setAuthToken()

  // Also while the socket is still connecting: the server might have already
  // received the old token.
  if (socket.active) {
    socket.disconnect()
    socket.connect()
  }
}

setAuthToken()
apiEventsEmitter.on('sessionId.set', refreshAuthToken)
apiEventsEmitter.on('sessionId.clear', refreshAuthToken)

// PRIVATE API
export const WebSocketContext: Context<WebSocketContextValue> = createContext<WebSocketContextValue>({
  socket,
  isConnected: false,
});

// PRIVATE API
export function WebSocketProvider({ children }: { children: ReactNode }) {
  const [isConnected, setIsConnected] = useState(
    // Our hooks need to be SSR-safe, and WebSockets don't work on the server,
    // so we should start with `false` and then update it on the client.
    false
  )

  useEffect(() => {
    setIsConnected(socket.connected)

    function onConnect() {
      setIsConnected(true)
    }

    function onDisconnect() {
      setIsConnected(false)
    }

    socket.on('connect', onConnect)
    socket.on('disconnect', onDisconnect)

    return () => {
      socket.off('connect', onConnect)
      socket.off('disconnect', onDisconnect)
    }
  }, [])

  return (
    <WebSocketContext.Provider value={{ socket, isConnected }}>
      {children}
    </WebSocketContext.Provider>
  );
}
