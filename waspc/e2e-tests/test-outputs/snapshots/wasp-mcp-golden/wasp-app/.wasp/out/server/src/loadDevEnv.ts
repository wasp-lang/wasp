import { config } from 'dotenv'

// The server and the db seeds both run from the Wasp project dir.
// It doesn't override the env variables that are already set.
config({ path: ".wasp/out/db/.env", quiet: true })
