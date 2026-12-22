import { once } from 'node:events'
import { defineHandler, fromNodeHandler } from 'nitro/h3'

import { getRunningServer } from './runningServer.js'

/**
 * Passes on the regular requests that Socket.IO makes until it can use a
 * WebSocket connection.
 */
export default defineHandler(async (event) => {
  const { webSocketHttpServer } = await getRunningServer()
  return fromNodeHandler(async (req, res) => {
    const responseClosed = once(res, 'close')
    webSocketHttpServer.emit('request', req, res)
    await responseClosed
  })(event)
})
