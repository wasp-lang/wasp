import { defineHandler } from 'nitro/h3'

import { makeNotFoundResponse } from './routes.js'

export default defineHandler(() => makeNotFoundResponse())
