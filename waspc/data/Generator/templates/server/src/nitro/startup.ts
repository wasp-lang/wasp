{{={= =}=}}
{=# isDevelopment =}
// This import has to stay first, because the other modules read the env
// variables when they load.
import '../loadDevEnv.js'

{=/ isDevelopment =}
import { definePlugin } from 'nitro'

import {
  closeRunningServer,
  replaceRunningServer,
  stopRunningServer,
} from './runningServer.js'

/**
 * Nitro runs this when the server starts. In development, it also runs it after
 * every change to the server's code.
 *
 * Nitro doesn't wait for it, so the server can receive requests before it
 * finishes. The handlers wait for the running server.
 */
export default definePlugin((nitroApp) => {
  void replaceRunningServer(loadAndStartServer).catch(handleStartupError)

  // In production, Nitro first calls `shutdown`, then waits for the requests
  // that already started, and then calls `close`. Development only has `close`.
  nitroApp.hooks.hook('shutdown', ({ waitUntil }) => {
    waitUntil(stopRunningServer())
  })
  nitroApp.hooks.hook('close', async () => {
    await closeRunningServer()
    if (import.meta.env.PROD) {
      exitIfStillRunning()
    }
  })
})

async function loadAndStartServer() {
  // Has to come first, so it also reports the errors thrown while the rest of
  // the server's code loads.
  await import('../uncaughtErrors.js')
  const { startServer } = await import('../server.js')
  return startServer()
}

async function handleStartupError(error: unknown): Promise<void> {
  try {
    const { reportFatalServerError } = await import('../uncaughtErrors.js')
    await reportFatalServerError(error, { source: 'startup' })
  } catch {
    // The code that reports errors can be what fails to load.
    console.error(error)
  }
  if (import.meta.env.PROD) {
    process.exit(1)
  }
  console.log('Waiting for file changes before starting the server...')
}

/**
 * The process ends on its own once nothing keeps it busy. The user's code can
 * have timers or connections that it never stops.
 */
function exitIfStillRunning(): void {
  setTimeout(() => process.exit(0), 1000).unref()
}
