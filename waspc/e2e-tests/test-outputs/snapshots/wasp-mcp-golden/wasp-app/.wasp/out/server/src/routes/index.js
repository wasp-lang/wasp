import express from 'express'
import operations from './operations/index.js'
import { globalMiddlewareConfigForExpress } from '../middleware/index.js'
import auth from './auth/index.js'
import { mcpRouter, mcpAppRouter } from '../mcp/router.js'


const router = express.Router()
const middleware = globalMiddlewareConfigForExpress()

router.use('/api/auth', middleware, auth)
router.use(mcpRouter)
router.use('/api/mcp-app', middleware, mcpAppRouter)
router.use('/api/operations', middleware, operations)
router.get('/api/up', middleware, function (_req, res) {
  res.status(200).json({ status: 'ok' })
})


export default router
