import type { IncomingMessage } from 'node:http'
import type { Duplex } from 'node:stream'
import { defineWebSocketHandler } from 'nitro/h3'

import { getRunningServer } from './runningServer.js'

type NodeUpgrade = {
  req: IncomingMessage
  upgrade?: { socket: Duplex; head: Buffer }
}

/** Passes WebSocket connections on to Socket.IO. */
export default defineWebSocketHandler({
  async upgrade(request) {
    const node = (request as { runtime?: { node?: NodeUpgrade } }).runtime?.node
    if (!node?.upgrade) {
      throw new Error("The WebSocket connection didn't come from Node.js.")
    }
    const { webSocketHttpServer } = await getRunningServer()
    const { socket, head } = node.upgrade
    webSocketHttpServer.emit('upgrade', node.req, socket, head)
    return { handled: true }
  },
})
