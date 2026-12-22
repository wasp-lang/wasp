// The rest of the code reads the env variables when it loads, so we have to load
// them first.
import './loadDevEnv.js'

await import('./dbSeed.js')
