import express from 'express'
import operations from './operations/index.js'
import { globalMiddlewareConfigForExpress } from '../middleware/index.js'
import auth from './auth/index.js'
import apis from './apis/index.js'
import { mcpRouter, mcpAppRouter } from '../mcp/router.js'


const router = express.Router()
const middleware = globalMiddlewareConfigForExpress()

// Pages and the user's APIs can also be under '/auth', and the global
// middleware (e.g. Helmet's headers) shouldn't reach them from here, so it only
// runs for the exact routes of Wasp's auth router. OPTIONS is for CORS.
const authRoutesMiddleware = express.Router()
authRoutesMiddleware.get('/auth/me', middleware)
authRoutesMiddleware.post('/auth/logout', middleware)
authRoutesMiddleware.post('/auth/exchange-code', middleware)
authRoutesMiddleware.post('/auth/email/login', middleware)
authRoutesMiddleware.post('/auth/email/signup', middleware)
authRoutesMiddleware.post('/auth/email/request-password-reset', middleware)
authRoutesMiddleware.post('/auth/email/reset-password', middleware)
authRoutesMiddleware.post('/auth/email/verify-email', middleware)
authRoutesMiddleware.get('/auth/google/login', middleware)
authRoutesMiddleware.get('/auth/google/callback', middleware)
authRoutesMiddleware.get('/auth/github/login', middleware)
authRoutesMiddleware.get('/auth/github/callback', middleware)
authRoutesMiddleware.get('/auth/slack/login', middleware)
authRoutesMiddleware.get('/auth/slack/callback', middleware)
authRoutesMiddleware.get('/auth/discord/login', middleware)
authRoutesMiddleware.get('/auth/discord/callback', middleware)
authRoutesMiddleware.get('/auth/microsoft/login', middleware)
authRoutesMiddleware.get('/auth/microsoft/callback', middleware)
authRoutesMiddleware.options('/auth/me', middleware)
authRoutesMiddleware.options('/auth/logout', middleware)
authRoutesMiddleware.options('/auth/exchange-code', middleware)
authRoutesMiddleware.options('/auth/email/login', middleware)
authRoutesMiddleware.options('/auth/email/signup', middleware)
authRoutesMiddleware.options('/auth/email/request-password-reset', middleware)
authRoutesMiddleware.options('/auth/email/reset-password', middleware)
authRoutesMiddleware.options('/auth/email/verify-email', middleware)
authRoutesMiddleware.options('/auth/google/login', middleware)
authRoutesMiddleware.options('/auth/google/callback', middleware)
authRoutesMiddleware.options('/auth/github/login', middleware)
authRoutesMiddleware.options('/auth/github/callback', middleware)
authRoutesMiddleware.options('/auth/slack/login', middleware)
authRoutesMiddleware.options('/auth/slack/callback', middleware)
authRoutesMiddleware.options('/auth/discord/login', middleware)
authRoutesMiddleware.options('/auth/discord/callback', middleware)
authRoutesMiddleware.options('/auth/microsoft/login', middleware)
authRoutesMiddleware.options('/auth/microsoft/callback', middleware)
router.use(authRoutesMiddleware)
router.use('/auth', auth)
router.use(mcpRouter)
router.use('/mcp-app', middleware, mcpAppRouter)
router.use('/operations', middleware, operations)
router.get('/up', middleware, function (_req, res) {
  res.status(200).json({ status: 'ok' })
})

// NOTE: Keep user-defined api routes last so they cannot override our routes.
// Additionally, do not add middleware to these routes here. Instead, we add
// it later to allow for middleware customization.
router.use(apis)

export default router
