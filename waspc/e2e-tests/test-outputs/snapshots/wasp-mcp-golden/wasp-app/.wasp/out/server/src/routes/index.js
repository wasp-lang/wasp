import express from 'express'
import operations from './operations/index.js'
import { globalMiddlewareConfigForExpress } from '../middleware/index.js'
import auth from './auth/index.js'
import { mcpRouter, mcpAppRouter } from '../mcp/router.js'


const router = express.Router()
const middleware = globalMiddlewareConfigForExpress()

// Pages and the user's APIs can also be under '/auth', and the global
// middleware (e.g. Helmet's headers) shouldn't reach them from here, so it only
// runs for the exact routes of Wasp's auth router. OPTIONS is for CORS.
const authRoutesMiddleware = express.Router()
authRoutesMiddleware.get('/auth/me', middleware)
authRoutesMiddleware.post('/auth/logout', middleware)
authRoutesMiddleware.post('/auth/username/login', middleware)
authRoutesMiddleware.post('/auth/username/signup', middleware)
authRoutesMiddleware.options('/auth/me', middleware)
authRoutesMiddleware.options('/auth/logout', middleware)
authRoutesMiddleware.options('/auth/username/login', middleware)
authRoutesMiddleware.options('/auth/username/signup', middleware)
router.use(authRoutesMiddleware)
router.use('/auth', auth)
router.use(mcpRouter)
router.use('/mcp-app', middleware, mcpAppRouter)
router.use('/operations', middleware, operations)
router.get('/up', middleware, function (_req, res) {
  res.status(200).json({ status: 'ok' })
})


export default router
