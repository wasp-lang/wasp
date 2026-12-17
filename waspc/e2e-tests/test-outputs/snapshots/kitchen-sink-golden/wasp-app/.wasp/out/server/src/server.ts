// This import has to stay first, so it also catches the errors thrown while
// the rest of the server's code loads.
import "./uncaughtErrors.js";

import http from 'http'
import { once } from 'node:events'

import app from './app.js'
import { config } from 'wasp/server'
import { makeErrorHandler, reportFatalServerError } from "wasp/server/errors";

import { serverSetup } from "../../../../src/serverSetup"
import type { ServerSetupFn } from 'wasp/server'
import type { ServerSetupFnContext } from 'wasp/server/types'

import { startPgBoss } from 'wasp/server/jobs/core/pgBoss'
import './jobs/core/allJobs.js'

import { init as initWebSocket } from './webSocket/initialization.js'

const startServer = async () => {
  await startPgBoss()

  const port = normalizePort(config.port)
  app.set('port', port)

  const server = http.createServer(app)

  const serverSetupFnContext: ServerSetupFnContext = { app, server }
  await (serverSetup as ServerSetupFn)(serverSetupFnContext)

  // Registered after `setupFn`, so:
  // 1. It sees every error, including the ones from the routes `setupFn` adds.
  // 2. The error handlers `setupFn` adds can override it.
  // It never passes an error on, so it replaces Express's default one.
  app.use(makeErrorHandler({ includeErrorDetails: config.isDevelopment }))

  await initWebSocket(server)

  // `once` rejects when listening fails, e.g. because the port is already in
  // use, which makes it a startup error.
  server.listen(port)
  await once(server, 'listening')

  const addr = server.address()
  const bind = typeof addr === 'string' ? 'pipe ' + addr : 'port ' + addr.port
  console.log('Server listening on ' + bind)
}

startServer().catch(async (error: unknown) => {
  await reportFatalServerError(error, { source: "startup" });
  process.exit(1);
});

/**
 * Normalize a port into a number, string, or false.
 */
function normalizePort (val) {
  const port = parseInt(val, 10)
  if (isNaN(port)) return val // named pipe
  if (port >= 0) return port // port number
  return false
}
