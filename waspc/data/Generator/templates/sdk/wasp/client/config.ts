{{={= =}=}}
import { stripTrailingSlash, type ClientConfig } from '@wasp/sdk'
import { env } from './env.js'

const apiUrl = stripTrailingSlash(env["{= serverUrlEnvVarName =}"])

// PUBLIC API
export const config: ClientConfig = {
  apiUrl,
}
