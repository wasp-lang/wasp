import type { WaspServer } from '../server.js'

/**
 * In development, Nitro runs the server's code again after it changes, in the
 * same process. Only `globalThis` survives that, so we need it to find the
 * server that the previous code started.
 */
const globalState = globalThis as typeof globalThis & {
  __waspRunningServer?: Promise<WaspServer>
}

/** Resolves when the server has started, and rejects if it can't start. */
export async function getRunningServer(): Promise<WaspServer> {
  if (!globalState.__waspRunningServer) {
    throw new Error("Wasp's server hasn't started.")
  }
  return globalState.__waspRunningServer
}

/** Starts a server, after the previous one has completely stopped. */
export function replaceRunningServer(
  startServer: () => Promise<WaspServer>,
): Promise<WaspServer> {
  const stopPreviousServer = closeRunningServer()
  const nextServer = stopPreviousServer.then(startServer)
  globalState.__waspRunningServer = nextServer
  return nextServer
}

/** Stops the work in the background, but requests can still finish. */
export async function stopRunningServer(): Promise<void> {
  const server = await getServerIfStarted()
  await server?.stop()
}

export async function closeRunningServer(): Promise<void> {
  const server = await getServerIfStarted()
  await server?.stop()
  await server?.disconnect()
}

function getServerIfStarted(): Promise<WaspServer | undefined> {
  return Promise.resolve(globalState.__waspRunningServer).catch(() => undefined)
}
