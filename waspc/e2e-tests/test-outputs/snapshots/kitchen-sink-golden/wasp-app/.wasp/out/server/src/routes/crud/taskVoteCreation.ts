import express from 'express'
import * as crud from '../../crud/taskVoteCreation.js'
import { createAction, createQuery } from '../../middleware/operations.js'
import auth from 'wasp/server/core/auth'

const _waspRouter = express.Router()

_waspRouter.use(auth)

_waspRouter.post(
    '/create',
    createAction(crud.createFn),
)

export const taskVoteCreation = _waspRouter
