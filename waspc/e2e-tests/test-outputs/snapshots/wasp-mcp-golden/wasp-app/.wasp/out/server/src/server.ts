import express, { type RequestHandler } from 'express'

import { config, prisma } from 'wasp/server'
import { makeErrorHandler, reportUnexpectedServerError } from 'wasp/server/errors'

import { createApp } from './app.js'
import { basePath } from './nitro/routes.js'




/**
 * Everything of the app's server that isn't a page or a file. Nitro owns the
 * HTTP server, and passes the requests and connections on to it.
 */
export type WaspServer = {
  handleRequest: RequestHandler
  /**
   * Stops everything that runs in the background. Requests keep working, so
   * the ones that already started can finish.
   */
  stop: () => Promise<void>
  /** Closes the database connections. Call it last. */
  disconnect: () => Promise<void>
}

export async function startServer(): Promise<WaspServer> {
  const stopFns: (() => unknown)[] = []
  const stop = async () => {
    // Stops them in the reverse order of how they started. It removes them from
    // the list, so they only run once.
    for (let stopFn = stopFns.pop(); stopFn; stopFn = stopFns.pop()) {
      await runAndReportError(stopFn)
    }
  }
  const disconnect = async () => {
    await runAndReportError(() => prisma.$disconnect())
  }

  try {
    const app = createApp()

    // Registered after `setupFn`, so:
    // 1. It sees every error, including the ones from the routes `setupFn` adds.
    // 2. The error handlers `setupFn` adds can override it.
    // It never passes an error on, so it replaces Express's default one.
    app.use(makeErrorHandler({ includeErrorDetails: config.isDevelopment }))

    return {
      handleRequest: express.Router().use(basePath || '/', app),
      stop,
      disconnect,
    }
  } catch (error: unknown) {
    await stop()
    await disconnect()
    throw error
  }
}

async function runAndReportError(fn: () => unknown): Promise<void> {
  try {
    await fn()
  } catch (error: unknown) {
    await reportUnexpectedServerError(error, { source: 'shutdown' })
  }
}
