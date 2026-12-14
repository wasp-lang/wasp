import express from 'express'

import { tasks } from './tasks.js'
import { taskVoteCreation } from './taskVoteCreation.js'

export const rootCrudRouter = express.Router()

rootCrudRouter.use('/tasks', tasks)
rootCrudRouter.use('/taskVoteCreation', taskVoteCreation)
