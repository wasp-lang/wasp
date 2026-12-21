import { makeJobSetup } from 'wasp/server/jobs/core/pgBoss'
import { uppercaseTextJob } from "../../../../../src/features/jobs/uppercaseText"
import { uppercaseTextJob as _waspJobDefinition } from "wasp/server/jobs"

export const jobSetup = makeJobSetup({
  job: _waspJobDefinition,
  jobFn: uppercaseTextJob,
})
