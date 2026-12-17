import express from 'express'

import { config } from "wasp/server";
import { makeErrorHandler } from "wasp/server/errors";
import indexRouter from './routes/index.js'

// TODO: Consider extracting most of this logic into createApp(routes, path) function so that
//   it can be used in unit tests to test each route individually.

const app = express()

// NOTE: Middleware are installed on a per-router or per-route basis.

app.use('/', indexRouter)

export const errorHandler = makeErrorHandler({ includeErrorDetails: config.isDevelopment })

// Registered right after Wasp's routes, so their errors never reach the error
// handlers that `server.setupFn` adds.
app.use(errorHandler)

export default app
