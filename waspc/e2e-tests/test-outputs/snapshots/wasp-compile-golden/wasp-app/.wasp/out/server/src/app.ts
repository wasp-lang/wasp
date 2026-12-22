import express, { type Express } from 'express'

import indexRouter from './routes/index.js'

// NOTE: Middleware are installed on a per-router or per-route basis.
export function createApp(): Express {
  const app = express()
  app.use('/', indexRouter)
  return app
}
