{{={= =}=}}
import express from 'express'
import operations from './operations/index.js'
import { globalMiddlewareConfigForExpress } from '../middleware/index.js'
{=# isAuthEnabled =}
import auth from './auth/index.js'
{=/ isAuthEnabled =}
{=# areThereAnyCustomApiRoutes =}
import apis from './apis/index.js'
{=/ areThereAnyCustomApiRoutes =}
{=# isMcpEnabled =}
import { mcpRouter, mcpAppRouter } from '../mcp/router.js'
{=/ isMcpEnabled =}


const router = express.Router()
const middleware = globalMiddlewareConfigForExpress()

{=# isAuthEnabled =}
// Pages and the user's APIs can also be under '{= authPath =}', and the global
// middleware (e.g. Helmet's headers) shouldn't reach them from here, so it only
// runs for the exact routes of Wasp's auth router. OPTIONS is for CORS.
const authRoutesMiddleware = express.Router()
{=# authRoutes =}
authRoutesMiddleware.{= method =}('{= path =}', middleware)
{=/ authRoutes =}
{=# authRoutePaths =}
authRoutesMiddleware.options('{= . =}', middleware)
{=/ authRoutePaths =}
router.use(authRoutesMiddleware)
router.use('{= authPath =}', auth)
{=/ isAuthEnabled =}
{=# isMcpEnabled =}
router.use(mcpRouter)
router.use('{= mcpAppPath =}', middleware, mcpAppRouter)
{=/ isMcpEnabled =}
router.use('{= operationsPath =}', middleware, operations)
router.get('{= upPath =}', middleware, function (_req, res) {
  res.status(200).json({ status: 'ok' })
})

{=# areThereAnyCustomApiRoutes =}
// NOTE: Keep user-defined api routes last so they cannot override our routes.
// Additionally, do not add middleware to these routes here. Instead, we add
// it later to allow for middleware customization.
router.use(apis)
{=/ areThereAnyCustomApiRoutes =}

export default router
