import express from 'express'
import operations from './operations/index.js'
import { globalMiddlewareConfigForExpress } from '../middleware/index.js'


const router = express.Router()
const middleware = globalMiddlewareConfigForExpress()

router.use('/api/operations', middleware, operations)
router.get('/api/up', middleware, function (_req, res) {
  res.status(200).json({ status: 'ok' })
})


export default router
