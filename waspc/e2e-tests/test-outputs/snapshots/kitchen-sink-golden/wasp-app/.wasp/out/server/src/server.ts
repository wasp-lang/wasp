import { createServer, type Server as HttpServer } from 'node:http'
import express, { type RequestHandler } from 'express'

import { config, prisma } from 'wasp/server'
import { makeErrorHandler, reportUnexpectedServerError } from 'wasp/server/errors'

import { createApp } from './app.js'
import { basePath } from './nitro/routes.js'

import { serverSetup } from "../../../../src/serverSetup"
import type { ServerSetupFn } from 'wasp/server'
import type { ServerSetupFnContext } from 'wasp/server/types'

import { startPgBoss } from 'wasp/server/jobs/core/pgBoss'
import { allJobSetups } from './jobs/core/allJobs.js'

import { init as initWebSocket } from './webSocket/initialization.js'

/**
 * Everything of the app's server that isn't a page or a file. Nitro owns the
 * HTTP server, and passes the requests and connections on to it.
 */
export type WaspServer = {
  handleRequest: RequestHandler
  /** Never listens. Socket.IO needs an HTTP server to receive events from. */
  webSocketHttpServer: HttpServer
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
    const { stop: stopPgBoss } = await startPgBoss(allJobSetups)
    stopFns.push(stopPgBoss)

    const app = createApp()

    // We removed `server` from the type in a way that shows an error message to
    // the users that still use it, so TypeScript would like us to include it.
    const setupFnContext = { app } as Partial<ServerSetupFnContext> as ServerSetupFnContext
    const setupFnResult: unknown = await (serverSetup as ServerSetupFn)(setupFnContext)
    // A setup function like `({ app }) => app.use(...)` returns the app, which
    // is a function too.
    if (typeof setupFnResult === 'function' && setupFnResult !== app) {
      stopFns.push(() => setupFnResult())
    }

    // Registered after `setupFn`, so:
    // 1. It sees every error, including the ones from the routes `setupFn` adds.
    // 2. The error handlers `setupFn` adds can override it.
    // It never passes an error on, so it replaces Express's default one.
    app.use(makeErrorHandler({ includeErrorDetails: config.isDevelopment }))

    const webSocketHttpServer = createServer()
    const { stop: stopWebSocket } = await initWebSocket(webSocketHttpServer)
    stopFns.push(stopWebSocket)

    return {
      handleRequest: express.Router().use(basePath || '/', app),
      webSocketHttpServer,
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
